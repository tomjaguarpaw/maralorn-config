{ pkgs, ... }:
{
  home.packages = [
    pkgs.wineWowPackages.wayland
    pkgs.winetricks
  ];
}
