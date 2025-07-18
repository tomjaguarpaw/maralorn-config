{ pkgs, ... }:
{
  home.packages = [
    pkgs.wineWowPackages.wayland
    pkgs.winetricks
    pkgs.cabextract
  ];
}
