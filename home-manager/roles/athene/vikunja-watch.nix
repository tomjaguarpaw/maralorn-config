{
  pkgs,
  lib,
  mylib,
  ...
}:
let
  restartSec = 10;
  rollover = horizon: onCalendar: {
    services."vikunja-rollover-${horizon}".Service = {
      Type = "oneshot";
      ExecStart = "${lib.getExe' pkgs.vikunja-tools "vikunja-rollover"} ${horizon}";
    };
    timers."vikunja-rollover-${horizon}" = {
      Timer.OnCalendar = onCalendar;
      Install.WantedBy = [ "timers.target" ];
    };
  };
in
{

  config.systemd.user = lib.mkMerge [
    {
      services.vikunja-watch = {
        Service = {
          ExecStart = lib.getExe' pkgs.vikunja-tools "vikunja-watch";
          Restart = "always";
          RestartSec = restartSec;
        };
        Unit.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
        Install.WantedBy = [ "default.target" ];
      };
    }
    (rollover "day" "*-*-* 05:00")
    (rollover "week" "Mon 05:00")
  ];
}
