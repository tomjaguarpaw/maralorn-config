{
  pkgs,
  lib,
  config,
  ...
}:
let
  statusLineScript = pkgs.writeShellScript "claude-statusline" ''
    input=$(${lib.getExe pkgs.jq} -rc '.')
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
in
{
  # Keep .claude.json inside the persisted ~/.claude directory, because claude-code doesn’t
  # work well with .claude.json being a bind-mounted file.
  home.sessionVariables.CLAUDE_CONFIG_DIR = "${config.home.homeDirectory}/.claude";

  # The hook rewrites commands to a bare `rtk`, so it must be on PATH.
  home.packages = builtins.attrValues { inherit (pkgs) rtk; };

  programs.claude-code = {
    enable = true;
    settings = {
      theme = "light-daltonized";
      awaySummaryEnabled = false;
      subagentModel = "sonnet";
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
      };
      disableClaudeAiConnectors = true;
      skipWebFetchPreflight = true;
      permissions.allow = [
        "mcp__ide__getDiagnostics"
        "WebSearch"
      ];
      permissions.defaultMode = "auto";
      env = {
        CLAUDE_CODE_AUTO_CONNECT_IDE = "true";
        # Presence-only switch: "0" and "false" disable the traffic just as "1" does, so the
        # only way back is deleting the line.
        CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
        CLAUDE_CODE_DISABLE_OFFICIAL_MARKETPLACE_AUTOINSTALL = "1";
      };
      hooks.PreToolUse = [
        {
          matcher = "Bash";
          hooks = [
            {
              type = "command";
              command = "${lib.getExe pkgs.rtk} hook claude";
            }
          ];
        }
      ];
      statusLine = {
        type = "command";
        command = "${statusLineScript}";
      };
    };
    context = ./claude-code/memory.md;
    # My comment/documentation conventions, loaded before any comment is written or edited.
    skills.commenting = ./claude-code/skills/commenting/SKILL.md;
    # Multi-agent workflow: the coordinate skill is the coordinator playbook, the four
    # agents are the roles it delegates to. Planners write briefs to <repo>/.agents/plans/,
    # which programs.git.ignores keeps out of every snapshot.
    skills.coordinate = ./claude-code/skills/coordinate/SKILL.md;
    agentsDir = ./claude-code/agents;
    # Started at every session, unlike the lazily-spawned lspServers.
    mcpServers = {
      nixos.command = lib.getExe pkgs.mcp-nixos;
      codebase-memory.command = lib.getExe pkgs.codebase-memory-mcp;
    };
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
