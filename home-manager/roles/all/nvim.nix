{
  lib,
  pkgs,
  ...
}:
let
  plugins =
    builtins.attrValues {
      inherit (pkgs.vimPlugins)
        LazyVim

        haskell-tools-nvim
        copilot-lua
        sidekick-nvim
        yanky-nvim
        blink-cmp
        blink-copilot
        conform-nvim
        dial-nvim
        flash-nvim
        friendly-snippets
        fzf-lua
        gh-nvim
        gitsigns-nvim
        grug-far-nvim
        haskell-snippets-nvim
        inc-rename-nvim
        lazydev-nvim
        lean-nvim
        litee-nvim
        lualine-nvim
        luasnip
        markdown-preview-nvim
        mini-ai
        mini-icons
        mini-pairs
        neo-tree-nvim
        noice-nvim
        nui-nvim
        nvim-lint
        nvim-lspconfig
        nvim-treesitter-textobjects
        nvim-ts-autotag
        persistence-nvim
        plenary-nvim
        render-markdown-nvim
        SchemaStore-nvim
        snacks-nvim
        todo-comments-nvim
        tokyonight-nvim
        trouble-nvim
        auto-save-nvim
        ts-comments-nvim
        typst-preview-nvim
        venv-selector-nvim
        bufferline-nvim
        which-key-nvim
        nvim-treesitter
        rainbow-delimiters-nvim
        ;
    }
    ++ [
      {
        name = "catppuccin";
        path = pkgs.vimPlugins.catppuccin-nvim;
      }
      {
        name = "LuaSnip";
        path = pkgs.vimPlugins.luasnip;
      }
    ];

  mkEntryFromDrv =
    drv:
    if lib.isDerivation drv then
      {
        name = "${lib.getName drv}";
        path = drv;
      }
    else
      drv;

  lazyPath = pkgs.linkFarm "lazy-plugins" (builtins.map mkEntryFromDrv plugins);
in
{
  home.packages = [
    pkgs.markdownlint-cli2
    (pkgs.writeShellScriptBin "vim-ai" ''
      exec env NVIM_AI=1 nvim "$@"
    '')
  ];
  programs.neovim = {
    enable = true;
    viAlias = true;
    vimAlias = true;
    plugins = [ pkgs.vimPlugins.lazy-nvim ];
    extraLuaConfig = ''
      lazyPath = "${lazyPath}"
      ${builtins.readFile ./nvim.lua}
    '';
  };
  xdg.configFile."nvim/parser".source =
    let
      parsers = pkgs.symlinkJoin {
        name = "treesitter-parsers";
        paths = pkgs.vimPlugins.nvim-treesitter.withAllGrammars.dependencies;
      };
    in
    "${parsers}/parser";
}
