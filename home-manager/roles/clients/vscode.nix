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
