{ config, ... }:
let
  inherit (config.myOptions.local) virtualHosts;
in
{
  services = {
    nginx.virtualHosts.${virtualHosts.alerts}.locations."/".proxyPass = "http://localhost:9093";
    prometheus = {
      alertmanagers = [ { static_configs = [ { targets = [ "localhost:9093" ]; } ]; } ];
      alertmanager = {
        enable = true;
        listenAddress = "0.0.0.0";
        extraFlags = [ "--data.retention 170h" ];
        configuration = {
          route = {
            group_by = [ "alert_type" ];
            group_wait = "60s";
            group_interval = "5m";
            repeat_interval = "168h";
            receiver = "alerts";
          };
          receivers = [ { name = "alerts"; } ];
        };
      };
    };
  };
}
