{ pkgs, ... }:
{
  programs.vscode = {
    enable = true;
    profiles.default = {
      extensions =
        let
          exts = pkgs.vscode-extensions;
        in
        builtins.attrValues {
          inherit (exts.github) copilot copilot-chat vscode-pull-request-github;
          inherit (exts.haskell) haskell;
          inherit (exts.justusadam) language-haskell;
          inherit (exts.jnoortheen) nix-ide;
          inherit (exts.eamodio) gitlens;
          inherit (exts.usernamehw) errorlens;
          inherit (exts.kamikillerto) vscode-colorize;
          inherit (exts.visualjj) visualjj;
        };
      # The following extensions need to be installed manually:
      # - catppuccin-vsc catppuccin-vsc-icons; (Because they want to write to themselves)
      # - Helix for vscode
      # - yuck
      userSettings = {
        # Haskell settings
        "haskell.formattingProvider" = "fourmolu";
        "haskell.manageHLS" = "PATH";

        # Nix settings
        "nix.enableLanguageServer" = true;
        "nix.serverPath" = "nil";
        "nix.serverSettings".nil.formatting.command = [ "nixfmt" ];

        # GitHub Copilot settings
        "github.copilot.nextEditSuggestions.enabled" = true;
        "github.copilot.chat.agent.thinkingTool" = true;
        "github.copilot.chat.codesearch.enabled" = true;

        # Editor settings
        "editor.fontLigatures" = true;
        "editor.fontSize" = 12;
        "editor.tabSize" = 3;
        "files.autoSave" = "onFocusChange";

        # Theme settings
        "workbench.colorTheme" = "Catppuccin Latte";
        "catppuccin.accentColor" = "blue";
        "workbench.iconTheme" = "catppuccin-latte";

        # Terminal settings
        "terminal.integrated.fontLigatures.enabled" = true;
        "terminal.integrated.fontSize" = 12;
      };
    };
  };
}
