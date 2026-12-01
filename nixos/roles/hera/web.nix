{ lib, ... }:
let
  locations."/".extraConfig = "return 301 https://blog.maralorn.de$request_uri;";
  forwards = [
    "athene.id"
    "rss"
    "notes"
    "home"
    "habitica"
    "books"
    "mq"
    "grocy"
    "jellyfin"
  ];
in
{
  networking.firewall.allowedTCPPorts = [
    80
    443
  ];
  security.acme.certs."hera.maralorn.de".keyType = "rsa4096";
  services = {
    nginx = {
      enable = true;
      virtualHosts = {
        "hera.maralorn.de" = {
          default = true;
          forceSSL = true;
          enableACME = true;
          inherit locations;
        };
        "maralorn.de" = {
          enableACME = true;
          forceSSL = true;
          inherit locations;
        };
      }
      // lib.genAttrs (map (x: "${x}.maralorn.de") forwards) (name: {
        enableACME = true;
        forceSSL = true;
        locations."/" = {
          proxyPass = "https://${name}";
          proxyWebsockets = true;
          extraConfig = ''
            proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
            proxy_set_header X-Real-IP $remote_addr;
          '';
        };
      });
    };
  };
  systemd.services.nginx.serviceConfig.Restart = "always";
}
