{ pkgs, lib, ... }:
let
  wallpaper = pkgs.fetchurl {
    url = "https://images-assets.nasa.gov/image/PIA12832/PIA12832~orig.jpg";
    hash = "sha256-3yhQlzspkpJL5aoeC7kuiJ5I5SJqv2eixwxI8PQMeVU=";
  };
in
{
  systemd.user.services.swaybg = {
    Unit = {
      Description = "wallpaper";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = "${lib.getExe pkgs.swaybg} --mode fill -i ${wallpaper}";
  };
}
