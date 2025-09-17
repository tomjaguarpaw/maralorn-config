{
  config,
  ...
}:
let
  cfg = config.services.open-webui;
  domain = config.myOptions.local.virtualHosts."ai";
in
{
  services = {
    open-webui = {
      enable = true;
      port = 8991;
      environment.WEBUI_AUTH = "False";
    };
    nginx.virtualHosts.${domain}.locations."/" = {
      proxyPass = "http://${toString cfg.host}:${toString cfg.port}/";
      proxyWebsockets = true;
    };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/private/open-webui" ];

}
