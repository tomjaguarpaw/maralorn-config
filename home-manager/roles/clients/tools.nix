{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      starship
      graphviz
      typst
      parallel
      texliveMedium
      ;
  };
}
