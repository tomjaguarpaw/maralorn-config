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
      ;
  };
}
