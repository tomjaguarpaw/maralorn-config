{ config, ... }:
let
  domain = config.myOptions.local.virtualHosts."books";
  clientId = "audiobookshelf";
in
{
  users.users.audiobookshelf.extraGroups = [ "ott" ];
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
      extraConfig = ''
        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_set_header X-Scheme $scheme;
        proxy_set_header X-Forwarded-Proto $scheme;
        proxy_redirect off;
      '';
    };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/audiobookshelf" ];
}
