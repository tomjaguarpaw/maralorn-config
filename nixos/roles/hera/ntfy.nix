{ config, ... }:
let
  hostName = config.myOptions.local.virtualHosts.ntfy;
in
{
  services = {
    ntfy-sh = {
      enable = true;
      # NTFY_AUTH_USERS; an env var replaces the YAML key of the same name, so users and tokens
      # are only ever declared here.
      environmentFile = config.age.secrets.ntfy-sh-env.path;
      settings = {
        base-url = "https://${hostName}";
        behind-proxy = true;
        auth-default-access = "deny-all";
        # UnifiedPush application servers publish anonymously to their up… topic.
        auth-access = [ "everyone:up*:write-only" ];
        # Overrides the module's mkDefault; "" means no attachment store.
        attachment-cache-dir = "";
      };
    };
    nginx.virtualHosts.${hostName}.locations."/" = {
      proxyPass = "http://${config.services.ntfy-sh.settings.listen-http}";
      proxyWebsockets = true;
      # Subscriptions are long-lived HTTP streams/websockets; upstream's nginx sample.
      extraConfig = ''
        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-For $remote_addr;
        proxy_buffering off;
        proxy_request_buffering off;
        proxy_send_timeout 3m;
        proxy_read_timeout 3m;
      '';
    };
  };
}
