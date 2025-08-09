{ config, ... }:
let
  port = 9999;
in
{
  services.nginx.virtualHosts.${config.myOptions.virtualHosts.arbtt}.locations."/" = {
    proxyPass = "http://localhost:${toString port}";
  };
}
