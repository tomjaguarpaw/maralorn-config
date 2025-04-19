{ pkgs, ... }:
let
  locations."/".extraConfig = "return 301 https://blog.maralorn.de$request_uri;";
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
      virtualHosts = {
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
        "athene.id.maralorn.de" = {
          enableACME = true;
          forceSSL = true;
          locations."/".proxyPass = "https://athene.id.maralorn.de";
        };
        "rss.maralorn.de" = {
          enableACME = true;
          forceSSL = true;
          locations."/".proxyPass = "https://rss.maralorn.de";
        };
        "notes.maralorn.de" = {
          enableACME = true;
          forceSSL = true;
          locations."/".proxyPass = "https://notes.maralorn.de";
        };
        "home.maralorn.de" = {
          enableACME = true;
          forceSSL = true;
          locations."/".proxyPass = "https://home.maralorn.de";
        };
      } // pkgs.privateValue { } "extra-sites";
    };
  };
  systemd.services.nginx.serviceConfig.Restart = "always";
}
