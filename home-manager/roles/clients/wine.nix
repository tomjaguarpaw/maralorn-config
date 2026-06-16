{ pkgs, ... }:
{
  home.packages = [
    pkgs.wineWow64Packages.wayland
    pkgs.winetricks
    pkgs.cabextract
  ];
}
