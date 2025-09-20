{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      starship
      graphviz
      typst
      parallel
      texliveMedium
      nix-diff
      nixpkgs-review
      delta # for nixpkgs-review
      glow # for nixpkgs-review
      ;
  };
}
