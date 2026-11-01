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
  systemd.user.services.gomuks = {
    Unit = {
      Description = "gomuks";
      StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
    Service = {
      ExecStart = lib.getExe pkgs.gomuks-web;
      Restart = "always";
      RestartSec = restartSec;
    };
    Install.WantedBy = [ "default.target" ];
  };
}
