{ pkgs, ... }:
let
  stripComments =
    str:
    (builtins.concatStringsSep "\n" (
      builtins.filter (x: builtins.typeOf x == "string") (builtins.split "//[^\n]*\n" str)
    ));
  fromJSONC = str: builtins.fromJSON (stripComments str);
  majorMode = builtins.fromJSON (builtins.readFile ./vspacecode-haskell.json);
  VSpaceCode = builtins.fetchGit {
    url = "https://github.com/VSpaceCode/VSpaceCode";
    ref = "master";
    rev = "90be4cd9c0d90dfdcb4ffce7724c1321f08778ea";
  };
in
{
  programs.opencode = {
    enable = true;
    settings.theme = "catppuccin";
  };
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
          #inherit (exts.catppuccin) catppuccin-vsc catppuccin-vsc-icons; (Needs to be installed manually, because it wants to write to themselves)
          inherit (exts.bodil) file-browser;
          inherit (exts.davidanson) vscode-markdownlint;
          inherit (exts.eamodio) gitlens;
          inherit (exts.haskell) haskell;
          inherit (exts.jnoortheen) nix-ide;
          inherit (exts.justusadam) language-haskell;
          inherit (exts.kahole) magit;
          inherit (exts.kamikillerto) vscode-colorize;
          inherit (exts.myriad-dreamin) tinymist;
          inherit (exts.prettier) prettier-vscode;
          inherit (exts.shd101wyy) markdown-preview-enhanced;
          inherit (exts.usernamehw) errorlens;
          inherit (exts.vscodevim) vim;
          inherit (exts.vspacecode) vspacecode whichkey;
          inherit (exts.yzhang) markdown-all-in-one;
        };
      keybindings = fromJSONC (builtins.readFile "${VSpaceCode}/src/configuration/keybindings.jsonc") ++ [
        {
          key = "ctrl+n";
          command = "vspacecode.space";
        }
      ];
      userSettings = {
        "vspacecode.bindingOverrides" = [
          {
            keys = [
              "m"
              "languageId:haskell"
            ];
            name = "Haskell";
            type = "bindings";
            bindings = majorMode;
          }
          {
            keys = [
              "m"
              "languageId:nix"
            ];
            name = "Nix";
            type = "bindings";
            bindings = majorMode;
          }
        ];

        # Haskell settings
        "haskell.formattingProvider" = "fourmolu";
        "haskell.manageHLS" = "PATH";
        "haskell.sessionLoading" = "multipleComponents";
        "haskell.plugin.ormolu.config.external" = true;
        "haskell.plugin.fourmolu.config.external" = true;
        "haskell.plugin.rename.config.crossModule" = true;
        "haskell.plugin.semanticTokens.globalOn" = true;

        # Nix settings
        "nix.enableLanguageServer" = true;
        "nix.serverPath" = "nil";
        "nix.serverSettings".nil.formatting.command = [ "nixfmt" ];

        "nix.hiddenLanguageServerErrors" = [
          "textDocument/formatting"
        ];
        "vim.handleKeys" = {
          "<C-n>" = false;
        };
        "vim.useSystemClipboard" = true;
        "vim.overrideCopy" = true;

        "workbench.startupEditor" = "none";
        "extensions.experimental.affinity"."vscodevim.vim" = 1;

        "github.copilot.nextEditSuggestions.enabled" = true;
        "github.copilot.chat.codesearch.enabled" = true;
        "chat.disableAIFeatures" = false;
        "chat.tools.urls.autoApprove" = {
          "http://hoogle.heilmannsoftware.net" = {
            "approveRequest" = true;
            "approveResponse" = true;
          };
        };

        # Editor settings
        "editor.fontLigatures" = true;
        "editor.fontSize" = 12;
        "editor.tabSize" = 3;
        "editor.rulers" = [
          80
          120
        ];
        "files.autoSave" = "onFocusChange";
        "editor.formatOnType" = true;
        "editor.renderWhitespace" = "trailing";

        # Theme settings
        "workbench.colorTheme" = "Catppuccin Latte";
        "catppuccin.accentColor" = "blue";
        "workbench.iconTheme" = "catppuccin-latte";

        # Terminal settings
        "terminal.integrated.fontLigatures.enabled" = true;
        "terminal.integrated.fontSize" = 12;
        "window.menuBarVisibility" = "toggle";
        "workbench.activityBar.location" = "hidden";
        "workbench.layoutControl.enabled" = false;
        "window.commandCenter" = false;
        "chat.commandCenter.enabled" = false;

        "workbench.navigationControl.enabled" = false;

      }
      // fromJSONC (builtins.readFile "${VSpaceCode}/src/configuration/settings.jsonc");

    };
  };
}
