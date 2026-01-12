{ pkgs, ... }:
{
  programs.vscode = {
    enable = true;
    profiles.default = {
      enableExtensionUpdateCheck = false;
      enableUpdateCheck = false;
      extensions =
        let
          exts = pkgs.vscode-extensions;
        in
        builtins.attrValues {
          inherit (exts.github)
            copilot-chat
            vscode-pull-request-github
            vscode-github-actions
            ;
          inherit (exts.haskell) haskell;
          inherit (exts.justusadam) language-haskell;
          #inherit (exts.catppuccin) catppuccin-vsc catppuccin-vsc-icons; (Needs to be installed manually, because it wants to write to themselves)
          inherit (exts.myriad-dreamin) tinymist;
          inherit (exts.prettier) prettier-vscode;
          inherit (exts.yzhang) markdown-all-in-one;
          inherit (exts.davidanson) vscode-markdownlint;
          inherit (exts.shd101wyy) markdown-preview-enhanced;
          inherit (exts.jnoortheen) nix-ide;
          inherit (exts.eamodio) gitlens;
          inherit (exts.usernamehw) errorlens;
          inherit (exts.asvetliakov) vscode-neovim;
          inherit (exts.kilocode) kilo-code;
          #inherit (exts.julianiaquinandi) nvim-ui-modifier;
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
        "nix.serverSettings".nil.formatting.command = [ "nixfmt" ];

        # GitHub Copilot settings
        "github.copilot.nextEditSuggestions.enabled" = true;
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
        "extensions.experimental.affinity" = {
          "asvetliakov.vscode-neovim" = 1;
        };
        "window.menuBarVisibility" = "toggle";
        "workbench.activityBar.location" = "hidden";
        "workbench.layoutControl.enabled" = false;
        "window.commandCenter" = false;
        "chat.commandCenter.enabled" = false;

        "workbench.navigationControl.enabled" = false;
      };
    };
  };
}
