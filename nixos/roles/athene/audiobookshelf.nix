{ config, ... }:
let
  domain = config.myOptions.local.virtualHosts."audiobooks";
  clientId = "audiobookshelf";
in
{
  services = {
    audiobookshelf.enable = true;
    kanidm.provision.systems.oauth2.${clientId} = {
      displayName = "Audiobooks";
      originUrl = [
        "https://${domain}/auth/openid/callback"
        "https://${domain}/auth/openid/mobile-redirect"
      ];
      originLanding = "https://${domain}/";
      scopeMaps.users = [
        "email"
        "openid"
        "profile"
      ];
    };
    nginx.virtualHosts.${domain}.locations."/" = {
      proxyPass = "http://127.0.0.1:${toString config.services.audiobookshelf.port}";
      proxyWebsockets = true;
    };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/audiobookshelf" ];
}
