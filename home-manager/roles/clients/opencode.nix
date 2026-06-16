{
  programs.opencode = {
    enable = true;
    tui.settings.theme = "catppuccin";
  };
  programs.claude-code = {
    enable = true;
    settings = {
      permissions.allow = [
        "mcp__ide__getDiagnostics"
        "WebSearch"
      ];
      env.CLAUDE_CODE_AUTO_CONNECT_IDE = "true";
    };
  };
}
