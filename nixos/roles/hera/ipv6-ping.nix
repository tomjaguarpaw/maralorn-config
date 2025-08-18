{ pkgs, ... }:
{
  systemd.services.ipv6-gateway-ping = {
    description = "Ping IPv6 gateway fe80::1 every 15 seconds";
    unitConfig.StartLimitIntervalSec = "60s";
    script = ''
      ${pkgs.iputils}/bin/ping -i 15 fe80::1%ens18
    '';
    serviceConfig = {
      Restart = "always";
      RestartSec = 5;
      DynamicUser = true;
    };
    wantedBy = [ "multi-user.target" ];
  };
}
