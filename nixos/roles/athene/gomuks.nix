{
  lib,
  mylib,
  pkgs,
  ...
}:
let
  restartSec = 10;
in
{
  systemd.services.gomuks = {
    wantedBy = [ "multi-user.target" ];
    description = "gomuks";
    environment.GOMUKS_ROOT = "/var/lib/gomuks";
    serviceConfig = {
      User = "maralorn";
      StateDirectory = "gomuks";
      ExecStart = lib.getExe pkgs.gomuks-web;
      Restart = "always";
      RestartSec = restartSec;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/gomuks" ];
}
