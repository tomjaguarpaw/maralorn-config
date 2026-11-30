{ config, ... }:
let
  domain = config.myOptions.local.virtualHosts.grocy;
  clientId = "grocy";
in
{
  services = {
    grocy = {
      enable = true;
      hostName = domain;
      settings = {
        currency = "EUR";
        calendar.firstDayOfWeek = 1;
      };
    };
    kanidm.provision.systems.oauth2.${clientId} = {
      displayName = "Grocy";
      originUrl = "https://${domain}/oauth2/callback";
      originLanding = "https://${domain}/";
      preferShortUsername = true;
      scopeMaps.users = [
        "email"
        "openid"
        "profile"
      ];
    };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/grocy" ];
}
