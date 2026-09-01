{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      copilot-language-server
      delta # for nixpkgs-review
      github-copilot-cli
      glow # for nixpkgs-review
      graphviz
      nix-diff
      nixpkgs-review
      parallel
      starship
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
