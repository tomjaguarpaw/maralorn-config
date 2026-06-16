{
  pkgs,
  config,
  lib,
  ...
}:
let
  address = "[::1]:8100";
  domain = config.myOptions.local.virtualHosts."rss";
  clientId = "miniflux";
  authHost = config.services.kanidm.server.settings.origin;
  scopes = [
    "email"
    "openid"
    "profile"
  ];
in
{
  environment.persistence.snapshoted.directories = [
    "/var/www/rss"
    "/var/lib/postgresql"
  ];
  services = {
    kanidm.provision.systems.oauth2.${clientId} = {
      displayName = "Miniflux";
      originUrl = "https://${domain}/oauth2/oidc/callback";
      originLanding = "https://${domain}/oauth2/oicd/redirect";
      scopeMaps.users = scopes;
    };
    miniflux = {
      enable = true;
      adminCredentialsFile = config.age.secrets.miniflux-admin-credentials.path;
      config = {
        POLLING_FREQUENCY = "525600"; # We don‘t want polling so we set this to a year.
        BATCH_SIZE = "1000"; # To make sure that all feeds can get refreshed. Default is 100, which is probably fine.
        LISTEN_ADDR = address;
        CLEANUP_ARCHIVE_UNREAD_DAYS = "-1";
        OAUTH2_PROVIDER = "oidc";
        OAUTH2_CLIENT_ID = clientId;
        OAUTH2_CLIENT_SECRET_FILE = "%d/oauth2-client-secret";
        OAUTH2_REDIRECT_URL = "https://${domain}/oauth2/oidc/callback";
        OAUTH2_OIDC_DISCOVERY_ENDPOINT = "${authHost}/oauth2/openid/${clientId}";
        OAUTH2_OIDC_PROVIDER_NAME = "id.maralorn.de";
        OAUTH2_USER_CREATION = 1;
        DISABLE_LOCAL_AUTH = 1;
        FETCHER_ALLOW_PRIVATE_NETWORKS = "1";
      };
    };
    nginx.virtualHosts = {
      ${domain}.locations."/" = {
        proxyPass = "http://${address}";
        proxyWebsockets = true;
      };
      ${config.myOptions.local.virtualHosts."rss-intern"}.locations."/" = {
        root = "/var/www/rss/";
        extraConfig = "autoindex on;";
      };
    };

  };
  systemd.services.refresh-miniflux = {
    script = "${lib.getExe pkgs.curl} -X PUT -H @$CREDENTIALS_DIRECTORY/auth-header https://${domain}/v1/feeds/refresh";
    startAt = "19:00";
    serviceConfig = {
      Type = "oneshot";
      LoadCredential = [ "auth-header:${config.age.secrets.miniflux-refresh-auth-header.path}" ];
    };
  };
  systemd.services.miniflux.serviceConfig.LoadCredential = [
    "oauth2-client-secret:${config.age.secrets.miniflux-oauth2-client-secret.path}"
  ];

}
