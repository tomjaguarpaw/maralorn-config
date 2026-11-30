{ config, ... }:
{
  services.grocy = {
    enable = true;
    hostName = config.myOptions.local.virtualHosts.grocy;
    settings = {
      currency = "EUR";
      calendar.firstDayOfWeek = 1;
    };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/grocy" ];
}
