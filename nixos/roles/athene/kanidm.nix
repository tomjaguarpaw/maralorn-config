{
  lib,
  config,
  pkgs,
  ...
}:
let
  domain = config.myOptions.local.virtualHosts."athene.id";
  certDir = config.security.acme.certs.${domain}.directory;
  users = pkgs.privateValue { } "kani-users";
in
{
  services = {
    kanidm = {
      package = pkgs.kanidm_1_11;
      server = {
        enable = true;
        settings = {
          origin = "https://${domain}";
          domain = "id.maralorn.de";
          tls_chain = "${certDir}/fullchain.pem";
          tls_key = "${certDir}/key.pem";
          online_backup = {
            versions = 3;
            schedule = "00 22 * * *";
          };
        };
      };
      client = {
        enable = true;
        settings.uri = "https://${domain}";
      };
      provision = {
        enable = true;
        persons = users;
        groups.users.members = builtins.attrNames users;
      };
    };
    nginx.virtualHosts.${domain}.locations."/".proxyPass = "https://127.0.0.1:8443";
  };
  environment = lib.mkIf config.has-persistence {
    persistence.snapshoted.directories = [ "/var/lib/kanidm" ];
  };
  systemd.services.kanidm.serviceConfig.SupplementaryGroups = [ "nginx" ];
}
