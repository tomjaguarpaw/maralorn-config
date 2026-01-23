# let
#   format_nix = [
#     "nix-output-monitor"
#     "config"
#     "nixpkgs"
#   ];
#   format_haskell = [
#     "nix-output-monitor"
#     "config"
#   ];
#   project_configs = builtins.zipAttrsWith (_: lib.concatLists) [
#     (lib.genAttrs format_haskell (_: [
#       {
#         name = "haskell";
#         auto-format = true;
#       }
#     ]))
#     (lib.genAttrs format_nix (_: [
#       {
#         name = "nix";
#         auto-format = true;
#       }
#     ]))
#   ];
# in
{

  home = {
    # activation.configureHelixProjects = lib.concatStringsSep "\n" (
    #   lib.mapAttrsToList (name: value: ''
    #     if [ -d "${config.home.homeDirectory}/git/${name}" ]; then
    #       mkdir -p "${config.home.homeDirectory}/git/${name}/.helix"
    #       ln -sf ${
    #         (pkgs.formats.toml { }).generate "languages.toml" { language = value; }
    #       } ${config.home.homeDirectory}/git/${name}/.helix/languages.toml
    #     fi
    #   '') project_configs
    # );
    sessionVariables = {
      EDITOR = "vim";
      PAGER = "less -FRX";
      VISUAL = "vim";
      #      COPILOT_API_KEY = pkgs.privateValue "" "copilot-api-key";
      #      GITHUB_COPILOT_TOKEN = pkgs.privateValue "" "copilot-api-key";
      #      HANDLER = "copilot";
    };
  };
  # programs.helix = {
  #   enable = true;
  #   settings = {
  #     theme = "catppuccin_latte";
  #     keys =
  #       let
  #         common_keys = {
  #           "C-s" = ":w";
  #           "C-f" = ":format";
  #         };
  #       in
  #       {
  #         normal = common_keys // {
  #           "C-r" = [
  #             "extend_to_line_bounds"
  #             ":reflow"
  #           ];
  #         };
  #         select = {
  #           "C-r" = [
  #             "extend_to_line_bounds"
  #             "join_selections"
  #             "keep_primary_selection"
  #             "extend_to_line_bounds"
  #             ":reflow"
  #           ];
  #         };
  #       };
  #     editor = {
  #       soft-wrap.enable = true;
  #       inline-diagnostics.cursor-line = "hint";
  #       end-of-line-diagnostics = "hint";
  #       whitespace.render = {
  #         space = "all";
  #         tab = "all";
  #       };
  #       rulers = [
  #         80
  #         100
  #         120
  #       ];
  #       lsp = {
  #         display-progress-messages = true;
  #         display-inlay-hints = true;
  #       };
  #       indent-guides.render = true;
  #       cursorline = true;
  #       cursorcolumn = true;
  #       auto-pairs = false;
  #       cursor-shape = {
  #         insert = "bar";
  #         normal = "underline";
  #       };
  #       color-modes = true;
  #       bufferline = "multiple";
  #       auto-save = true;
  #     };
  #   };
  #   languages = {
  #     language-server = {
  #       haskell-language-server.config = {
  #         formattingProvider = "fourmolu";
  #         sessionLoading = "multipleComponents";
  #       };
  #       tinymist = {
  #         command = "tinymist";
  #         config = {
  #           preview.background = {
  #             enabled = true;
  #             args = [
  #               "--data-plane-host=127.0.0.1:0"
  #               "--invert-colors=never"
  #               "--open"
  #             ];
  #           };
  #         };
  #       };
  #       mpls.command = lib.getExe pkgs.mpls;
  #     };
  #     language = [
  #       {
  #         name = "typst";
  #         language-servers = [ "tinymist" ];
  #       }
  #       {
  #         name = "markdown";
  #         language-servers = [ "mpls" ];
  #       }
  #       {
  #         name = "haskell";
  #         language-servers = [
  #           "haskell-language-server"
  #         ];
  #       }
  #       {
  #         name = "nix";
  #         language-servers = [
  #           "nil"
  #         ];
  #         formatter.command = "nixfmt";
  #       }
  #     ];
  #   };
  # };
}
