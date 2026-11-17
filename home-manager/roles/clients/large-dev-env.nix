{ pkgs, ... }:
{
  home = {
    packages = builtins.attrValues {
      inherit (pkgs.python3Packages) python-lsp-server;
      inherit (pkgs)
        typescript-language-server
        rust-analyzer # rust language server
        taplo # toml language server
        texlab # latex language server
        lean4 # lean language server
        yaml-language-server
        ltex-ls # languagetool support for markdown
        lua-language-server
        stylua
        go
        gdb
        statix
        shfmt
        astyle
        nodejs
        tailwindcss
        ;
    };
  };
}
