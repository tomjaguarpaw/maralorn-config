{ pkgs, ... }:
{
  home.packages = [ pkgs.abs-import ];
}
