{
  pkgs,
  lib,
  config,
  ...
}:
let
  statusLineScript = pkgs.writeShellScript "claude-statusline" ''
    input=$(${lib.getExe pkgs.jq} -rc '.')
    printf '%s' "$input" | ${lib.getExe agentStatusHook}
    cwd=$(printf '%s' "$input" | ${lib.getExe pkgs.jq} -r '.cwd')
    model=$(printf '%s' "$input" | ${lib.getExe pkgs.jq} -r '.model.display_name')
    # Build "ctx:N% (Tk)" from the input-only token usage, or empty if unavailable.
    ctx=$(printf '%s' "$input" | ${lib.getExe pkgs.jq} -r '
      if .context_window.used_percentage == null then empty
      else
        (.context_window.used_percentage | round | tostring) as $pct
        | (.context_window.total_input_tokens // 0) as $tok
        | (if $tok >= 1000 then ((($tok / 100 | floor) / 10 | tostring) + "k") else ($tok | tostring) end) as $tokfmt
        | "ctx:\($pct)% (\($tokfmt))"
      end')

    # Build "<reset>:N% <reset>:N%" from the rate-limit usage, where <reset> is the
    # time left until each window resets (e.g. "2h13m", "3d4h"). These fields only
    # appear for Pro/Max accounts after the first API response, so a window is
    # dropped (and the whole string emptied) when its data is absent.
    usage=$(printf '%s' "$input" | ${lib.getExe pkgs.jq} -r '
      def fmt(s):
        (if s < 0 then 0 else s end | floor) as $s
        | ($s / 86400 | floor) as $d
        | (($s % 86400) / 3600 | floor) as $h
        | (($s % 3600) / 60 | floor) as $m
        | if $d > 0 then "\($d)d\($h)h"
          elif $h > 0 then "\($h)h\($m)m"
          else "\($m)m" end;
      def win(w):
        (w.used_percentage // empty) as $p
        | (w.resets_at // empty) as $r
        | "\(fmt($r - now)):\($p | round)%";
      [ win(.rate_limits.five_hour), win(.rate_limits.seven_day) ]
      | join(" ")')

    # Render the starship left prompt from the session's working directory.
    # --cmd-duration=0 suppresses duration on the left side.
    # --status=0 uses the success (green) colour for the character module.
    # STARSHIP_SHELL=zsh keeps all modules enabled (an empty value disables git);
    # the resulting "%{ %}" prompt-escape wrappers are stripped below.
    prompt=$(cd "$cwd" 2>/dev/null && PWD="$cwd" STARSHIP_SHELL=zsh ${lib.getExe pkgs.starship} prompt --cmd-duration=0 --status=0 2>/dev/null)

    # Strip zsh's literal-escape wrappers ("%{" and "%}") so they don't render as text.
    prompt=$(printf '%s' "$prompt" | sed 's/%[{}]//g')

    # Strip the trailing character module: the "λ" symbol (with its ANSI colour
    # codes and surrounding spaces) that starship appends as the input cursor.
    prompt=$(printf '%s' "$prompt" | sed 's/[[:space:]]*\(\x1b\[[0-9;]*m\)*λ[[:space:]]*\(\x1b\[[0-9;]*m\)*[[:space:]]*$//')

    # Render context usage first, then model name, both in black for readability.
    prefix=""
    if [ -n "$ctx" ]; then
      prefix="\x1b[30m$ctx\x1b[0m "
    fi
    prefix="$prefix\x1b[30m$model\x1b[0m"
    if [ -n "$usage" ]; then
      prefix="$prefix \x1b[30m$usage\x1b[0m"
    fi

    printf '%b  %s\n' "$prefix" "$prompt"
  '';
  agentStatusHook = pkgs.writeShellApplication {
    name = "claude-agent-status";
    runtimeInputs = builtins.attrValues { inherit (pkgs) coreutils jq util-linux; };
    text = ''
      trap '[ -z "''${tmp:-}" ] || rm -f "$tmp"; exit 0' EXIT
      [ -n "''${KITTY_PID-}" ] || exit 0
      fields=$(jq -c '{
        event: (.hook_event_name // "StatusLine"),
        session: .session_id,
        cwd,
        subagent: (.agent_id != null),
        interrupt: (.is_interrupt == true),
        background: ([.background_tasks[]? | select(.type == "subagent")] != []),
        prompt: (.prompt // null | if . == null then null else gsub("\\s+"; " ") | .[0:200] end),
        name: .session_name,
        contextPercent: .context_window.used_percentage,
        contextTokens: .context_window.total_input_tokens
      }')
      event=$(jq -r .event <<<"$fields")
      session=$(jq -r .session <<<"$fields")
      dir="$HOME/.claude/agent-status"
      file="$dir/$session.json"
      mkdir -p "$dir"
      exec 9<"$dir"
      flock 9
      case "$event" in
        SessionEnd)
          rm -f "$file"
          exit 0
          ;;
        StatusLine)
          [ -e "$file" ] || exit 0
          state=""
          ;;
        SessionStart | StopFailure) state=idle ;;
        Stop)
          if [ "$(jq -r .background <<<"$fields")" = true ]; then state=background; else state=idle; fi
          ;;
        UserPromptSubmit) state=busy ;;
        PostToolUse | PostToolUseFailure)
          [ "$(jq -r .subagent <<<"$fields")" = false ] || exit 0
          if [ "$(jq -r .interrupt <<<"$fields")" = true ]; then state=idle; else state=busy; fi
          ;;
        PreToolUse | Notification) state=waiting ;;
        *) exit 0 ;;
      esac
      previous=$(jq -cs '(last | objects) // {}' "$file" 2>/dev/null) || previous='{}'
      new=$(jq -n -c \
        --argjson fields "$fields" \
        --argjson previous "$previous" \
        --argjson kittyPid "$KITTY_PID" \
        --arg state "$state" \
        'if $fields.event == "StatusLine" then
          $previous + {
            name: $fields.name,
            contextPercent: $fields.contextPercent,
            contextTokens: $fields.contextTokens
          }
        else
          $previous + {
            kittyPid: $kittyPid,
            cwd: $fields.cwd,
            state: $state,
            started: ($previous.started // (now | floor)),
            since: (if $previous.state == $state then $previous.since else (now | floor) end),
            prompt: (if $fields.event == "UserPromptSubmit" then $fields.prompt else $previous.prompt end)
          }
        end')
      [ "$new" != "$previous" ] || exit 0
      tmp=$(mktemp "$dir/.$session.XXXXXX")
      printf '%s\n' "$new" >"$tmp"
      mv "$tmp" "$file"
    '';
  };
in
{
  # Keep .claude.json inside the persisted ~/.claude directory, because claude-code doesn’t
  # work well with .claude.json being a bind-mounted file.
  home.sessionVariables.CLAUDE_CONFIG_DIR = "${config.home.homeDirectory}/.claude";

  programs.claude-code = {
    enable = true;
    settings = {
      theme = "light-daltonized";
      awaySummaryEnabled = false;
      preferredNotifChannel = "notifications_disabled";
      subagentModel = "sonnet";
      voice = {
        enabled = true;
        mode = "tap";
      };
      skillOverrides = {
        dataviz = "off";
        "code-review" = "user-invocable-only";
        simplify = "user-invocable-only";
        init = "user-invocable-only";
        "security-review" = "user-invocable-only";
        loop = "user-invocable-only";
        schedule = "user-invocable-only";
        "update-config" = "user-invocable-only";
        "keybindings-help" = "user-invocable-only";
        "fewer-permission-prompts" = "user-invocable-only";
        "anthropic-skills:docs" = "user-invocable-only";
        "anthropic-skills:docx" = "user-invocable-only";
        "anthropic-skills:google-workspace" = "user-invocable-only";
        "anthropic-skills:import-memory" = "user-invocable-only";
        "anthropic-skills:morning" = "user-invocable-only";
        "anthropic-skills:pdf" = "user-invocable-only";
        "anthropic-skills:pptx" = "user-invocable-only";
        "anthropic-skills:skill-creator" = "user-invocable-only";
        "anthropic-skills:xlsx" = "user-invocable-only";
        "claude-api" = "user-invocable-only";
        run = "user-invocable-only";
        "plugin-authoring" = "user-invocable-only";
        "artifact-design" = "user-invocable-only";
        "artifact-diagramming" = "user-invocable-only";
        "artifact-capabilities" = "user-invocable-only";
      };
      enableArtifact = false;
      enableWorkflows = false;
      disableClaudeAiConnectors = true;
      skipWebFetchPreflight = true;
      permissions = {
        allow = [
          "mcp__ide__getDiagnostics"
          "WebSearch"
        ];
        deny = [
          "ShareOnboardingGuide"
          "ReportFindings"
        ];
        defaultMode = "auto";
      };
      hooks =
        let
          agentStatus = matcher: [
            (
              lib.optionalAttrs (matcher != null) { inherit matcher; }
              // {
                hooks = [
                  {
                    type = "command";
                    command = lib.getExe agentStatusHook;
                  }
                ];
              }
            )
          ];
        in
        {
          SessionStart = agentStatus null;
          UserPromptSubmit = agentStatus null;
          PreToolUse = agentStatus "AskUserQuestion";
          PostToolUse = agentStatus null;
          PostToolUseFailure = agentStatus null;
          Notification = agentStatus "permission_prompt|elicitation_dialog|elicitation_url_dialog|agent_needs_input";
          Stop = agentStatus null;
          StopFailure = agentStatus null;
          SessionEnd = agentStatus null;
        };
      env = {
        CLAUDE_CODE_AUTO_CONNECT_IDE = "true";
        CLAUDE_CODE_ENABLE_CFC = "1";
        CLAUDE_CODE_EXPERIMENTAL_CODE_MODE = "1";
        # Remote Control needs feature-flag evaluation, which CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC,
        # DISABLE_TELEMETRY and DO_NOT_TRACK all switch off, so only the remaining switches are set.
        CLAUDE_CODE_DISABLE_OFFICIAL_MARKETPLACE_AUTOINSTALL = "1";
        DISABLE_ERROR_REPORTING = "1";
        DISABLE_BUG_COMMAND = "1";
      };
      statusLine = {
        type = "command";
        command = "${statusLineScript}";
      };
    };
    context = ./claude-code/memory.md;
    # My comment/documentation conventions, loaded before any comment is written or edited.
    skills.commenting = ./claude-code/skills/commenting/SKILL.md;
    # The roles the coordinator prompt (claude-sandbox.nix) delegates to. Briefs live in Backlog.md
    # tasks under <repo>/.agents/backlog/, which programs.git.ignores keeps out of every snapshot.
    agentsDir = ./claude-code/agents;
    # Bare commands, not `lib.getExe`: claude-code resolves them against the spawning
    # process's PATH, so a devshell copy wins over the one in the global profile.
    lspServers = {
      nix = {
        command = "nil";
        extensionToLanguage.".nix" = "nix";
      };
      haskell = {
        command = "haskell-language-server-wrapper";
        args = [ "--lsp" ];
        extensionToLanguage.".hs" = "haskell";
      };
      typescript = {
        command = "typescript-language-server";
        args = [ "--stdio" ];
        extensionToLanguage = {
          ".ts" = "typescript";
          ".tsx" = "typescriptreact";
          ".js" = "javascript";
          ".jsx" = "javascriptreact";
        };
      };
      python = {
        command = "pylsp";
        extensionToLanguage.".py" = "python";
      };
      lua = {
        command = "lua-language-server";
        extensionToLanguage.".lua" = "lua";
      };
      latex = {
        command = "texlab";
        extensionToLanguage = {
          ".tex" = "latex";
          ".bib" = "bibtex";
        };
      };
      toml = {
        command = "taplo";
        args = [
          "lsp"
          "stdio"
        ];
        extensionToLanguage.".toml" = "toml";
      };
      yaml = {
        command = "yaml-language-server";
        args = [ "--stdio" ];
        extensionToLanguage = {
          ".yaml" = "yaml";
          ".yml" = "yaml";
        };
      };
      rust = {
        command = "rust-analyzer";
        extensionToLanguage.".rs" = "rust";
      };
    };
  };
}
