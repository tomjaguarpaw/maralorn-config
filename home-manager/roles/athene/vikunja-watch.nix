{
  pkgs,
  lib,
  mylib,
  ...
}:
let
  restartSec = 10;
in
{

  config.systemd.user.services.vikunja-watch = {
    Service = {
      ExecStart = lib.getExe' pkgs.vikunja-tools "vikunja-watch";
      Restart = "always";
      RestartSec = restartSec;
    };
    Unit.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    Install.WantedBy = [ "default.target" ];
  };
}
