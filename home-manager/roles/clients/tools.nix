{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      copilot-language-server
      github-copilot-cli
      glow # for nixpkgs-review
      graphviz
      inbox
      nix-diff
      nixpkgs-review
      parallel
      texliveMedium
      tinymist
      typst
      typstyle
      poppler-utils
      pdftk
      qpdf
      ;
  };
}
