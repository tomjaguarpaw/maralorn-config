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
    environment = {
      GOMUKS_ROOT = "/var/lib/gomuks";
      GOMUKS_CACHE_HOME = "/var/cache/gomuks";
      GOMUKS_LOGS_HOME = "/var/log/gomuks";
    };
    serviceConfig = {
      User = "maralorn";
      StateDirectory = "gomuks";
      CacheDirectory = "gomuks";
      LogsDirectory = "gomuks";
      ExecStart = lib.getExe pkgs.gomuks-web;
      Restart = "always";
      RestartSec = restartSec;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/gomuks" ];
  environment.persistence.unsnapshoted.directories = [
    "/var/cache/gomuks"
    "/var/log/gomuks"
  ];
}
