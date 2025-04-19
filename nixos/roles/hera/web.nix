{ pkgs, lib, ... }:
let
  locations."/".extraConfig = "return 301 https://blog.maralorn.de$request_uri;";
  forwards = [
    "athene.id"
    "rss"
    "notes"
    "home"
  ];
in
{
  networking.firewall.allowedTCPPorts = [
    80
    443
  ];
  security.acme.certs."hera.m-0.eu".keyType = "rsa4096";
  services = {
    nginx = {
      enable = true;
      virtualHosts =
        {
          "hera.m-0.eu" = {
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
        // pkgs.privateValue { } "extra-sites"
        // lib.genAttrs (map (x: "${x}.maralorn.de") forwards) (name: {
          enableACME = true;
          forceSSL = true;
          locations."/" = {
            proxyPass = "https://${name}";
            proxyWebsockets = true;
          };
        });
    };
  };
  systemd.services.nginx.serviceConfig.Restart = "always";
}
