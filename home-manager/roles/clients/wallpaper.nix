{
  pkgs,
  lib,
  config,
  ...
}:
{
  systemd.user.services.swaybg = {
    Unit = {
      Description = "wallpaper";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = "${lib.getExe pkgs.swaybg} --mode fill -i ${config.programs.swaylock.settings.image}";
  };
}
