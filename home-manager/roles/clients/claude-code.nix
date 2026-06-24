{ pkgs, lib, ... }:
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

    printf '%b  %s\n' "$prefix" "$prompt"
  '';
in
{
  programs.claude-code = {
    enable = true;
    settings = {
      theme = "light-daltonized";
      awaySummaryEnabled = false;
      permissions.allow = [
        "mcp__ide__getDiagnostics"
        "WebSearch"
      ];
      env.CLAUDE_CODE_AUTO_CONNECT_IDE = "true";
      statusLine = {
        type = "command";
        command = "${statusLineScript}";
      };
    };
  };
}
