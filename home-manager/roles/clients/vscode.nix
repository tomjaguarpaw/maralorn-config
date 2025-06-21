{ pkgs, ... }:
{
  programs.vscode = {
    enable = true;
    profiles.default = {
      extensions = with pkgs.vscode-extensions; [
        # AI coding assistance
        github.copilot
        github.copilot-chat

        # Haskell support
        haskell.haskell
        justusadam.language-haskell

        # Nix support
        jnoortheen.nix-ide

        # General development tools
        eamodio.gitlens
        usernamehw.errorlens
        github.vscode-pull-request-github

        # Editor enhancements
        kamikillerto.vscode-colorize

        visualjj.visualjj
      ];

      userSettings = {
        # Haskell settings
        "haskell.formattingProvider" = "fourmolu";
        "haskell.manageHLS" = "PATH";

        # Nix settings
        "nix.enableLanguageServer" = true;
        "nix.serverPath" = "nil";

        # Editor settings
        "editor.fontLigatures" = true;
        "editor.fontFamiliy" = "monospace";
        "editor.tabSize" = 3;

        "workbench.colorTheme" = "Visual Studio Light";
        "nix.serverSettings" = {
          "nil" = {
            "formatting" = {
              "command" = [ "nixfmt" ];
            };
          };
        };
        "files.autoSave" = "onFocusChange";
      };
    };
  };
}
