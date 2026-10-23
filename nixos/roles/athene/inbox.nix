{
  config,
  lib,
  mylib,
  pkgs,
  ...
}:
let
  port = 3798;
  restartSec = 10;
in
{
  systemd.services.inbox = {
    wantedBy = [ "multi-user.target" ];
    description = "inbox";
    path = [ config.home-manager.users.maralorn.home.path ];
    serviceConfig = {
      User = "maralorn";
      ExecStart = "${lib.getExe pkgs.inbox} ${toString port}";
      Restart = "always";
      RestartSec = restartSec;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
  services.nginx.virtualHosts.${config.myOptions.local.virtualHosts.inbox}.locations."/" = {
    proxyPass = "http://127.0.0.1:${toString port}";
    proxyWebsockets = true;
  };
}
