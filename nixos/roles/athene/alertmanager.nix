{ config, ... }:
let
  inherit (config.m-0) virtualHosts;
in
{
  systemd.services.alertmanager.serviceConfig.LoadCredential = [
    "webhook_secret:${config.age.secrets.matrix-alertmanager-webhook.path}"
  ];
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
          receivers = [
            {
              name = "alerts";
              webhook_configs = [
                {
                  send_resolved = false;
                  url = "http://localhost:4051/alerts";
                  http_config.basic_auth = {
                    username = "alertmanager";
                    password_file = "$CREDENTIALS_DIRECTORY/webhook_secret";
                  };
                }
              ];
            }
          ];
        };
      };
    };
  };
}
