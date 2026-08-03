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

        # These plugins are all required by one of
        #   * LazyVim defaults
        #   * LazyVim extras enabled in nvim.lua
        #   * manually enabled in nvim.lua
        SchemaStore-nvim
        auto-save-nvim
        blink-cmp
        blink-copilot
        bufferline-nvim
        claudecode-nvim
        conform-nvim
        copilot-lua
        dial-nvim
        flash-nvim
        friendly-snippets
        fzf-lua
        gh-nvim
        gitsigns-nvim
        grug-far-nvim
        guess-indent-nvim
        haskell-snippets-nvim
        haskell-tools-nvim
        inc-rename-nvim
        lazydev-nvim
        lean-nvim
        litee-nvim
        lualine-nvim
        luasnip
        markdown-preview-nvim
        mini-ai
        mini-files
        mini-hipatterns
        mini-icons
        mini-pairs
        mini-surround
        neo-tree-nvim
        noice-nvim
        nui-nvim
        nvim-lint
        nvim-lspconfig
        nvim-treesitter
        nvim-treesitter-textobjects
        nvim-treesitter-context
        nvim-ts-autotag
        persistence-nvim
        plenary-nvim
        rainbow-delimiters-nvim
        render-markdown-nvim
        sidekick-nvim
        snacks-nvim
        todo-comments-nvim
        tokyonight-nvim
        trouble-nvim
        ts-comments-nvim
        typst-preview-nvim
        venv-selector-nvim
        vimtex
        which-key-nvim
        yanky-nvim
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

  # nvim-treesitter's main branch (shipped since nixos 26.05) only treats a
  # parser as "installed" if it lives in its `install_dir` (with `parser/` and
  # `queries/` subdirs); it does not scan the general runtimepath. So we build a
  # combined dir of all nix-supplied grammars (parsers + their queries) and point
  # `install_dir` at it from nvim.lua. See nvim.lua for the matching plugin spec.
  treesitterParsers = pkgs.symlinkJoin {
    name = "treesitter-parsers";
    paths = pkgs.vimPlugins.nvim-treesitter.withAllGrammars.dependencies;
  };
in
{
  home.packages = [
    pkgs.markdownlint-cli2
    (pkgs.writeShellScriptBin "vim-ai" ''
      root=$(${lib.getExe pkgs.jujutsu} root --ignore-working-copy 2>/dev/null)
      if [ -z "$root" ]; then
        echo "vim-ai: not inside a jj repository; refusing to start AI nvim." >&2
        exit 1
      fi
      if [ ! -e "$root/AGENTS.md" ]; then
        echo "vim-ai: no AGENTS.md at workspace root ($root); refusing to start AI nvim." >&2
        exit 1
      fi
      exec env NVIM_AI=1 nvim "$@"
    '')
  ];
  programs.neovim = {
    enable = true;
    viAlias = true;
    vimAlias = true;
    withRuby = false; # New default since hm 26.05, setting required by stateVersion
    withPython3 = false; # New default since hm 26.05, setting required by stateVersion
    plugins = [ pkgs.vimPlugins.lazy-nvim ];
    initLua = ''
      lazyPath = "${lazyPath}"
      treesitterParsers = "${treesitterParsers}"
      ${builtins.readFile ./nvim.lua}
    '';
  };
}
