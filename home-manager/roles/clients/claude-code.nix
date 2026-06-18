{
  programs.claude-code = {
    enable = true;
    settings = {
      theme = "light-daltonized";
      permissions.allow = [
        "mcp__ide__getDiagnostics"
        "WebSearch"
      ];
      env.CLAUDE_CODE_AUTO_CONNECT_IDE = "true";
    };
  };
}
