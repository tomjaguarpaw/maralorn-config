{
  pkgs,
  lib,
  ...
}:
{
  systemd.user.services.nm-applet = {
    Unit = {
      Description = "NetworkManager tray applet";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = "${lib.getExe' pkgs.networkmanagerapplet "nm-applet"} --indicator";
  };
}
