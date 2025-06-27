{
  pkgs,
  lib,
  ...
}:
{
  systemd.user.services.emote = {
    Unit = {
      Description = "emoji daemon";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
    };
    Install.WantedBy = [ "niri.service" ];
    Service.ExecStart = lib.getExe pkgs.emote;
  };
}
