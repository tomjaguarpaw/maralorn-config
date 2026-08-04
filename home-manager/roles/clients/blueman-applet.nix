{
  pkgs,
  lib,
  ...
}:
{
  systemd.user.services.blueman-applet = {
    Unit = {
      Description = "Blueman bluetooth tray applet";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    #Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = lib.getExe' pkgs.blueman "blueman-applet";
  };
}
