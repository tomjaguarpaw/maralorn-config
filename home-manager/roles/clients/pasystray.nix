{
  pkgs,
  lib,
  ...
}:
{
  systemd.user.services.pasystray = {
    Unit = {
      Description = "PulseAudio/PipeWire tray applet";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = lib.getExe pkgs.pasystray;
  };
}
