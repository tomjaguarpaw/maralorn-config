{ pkgs, lib, ... }:
{
  systemd.user = {
    services.protokoll = {
      Unit.Description = "Protokoll reminder";
      Service = {
        Type = "oneshot";
        ExecStart = "${lib.getExe' pkgs.libnotify "notify-send"} --app-name=Protokoll --hint=string:x-canonical-private-synchronous:protokoll Protokoll";
      };
    };
    timers.protokoll = {
      Unit = {
        Description = "Hourly Protokoll reminder";
        After = [ "graphical-session.target" ];
        PartOf = [ "graphical-session.target" ];
      };
      Timer.OnCalendar = "hourly";
      Install.WantedBy = [ "graphical-session.target" ];
    };
  };
}
