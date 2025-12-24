{ config, ... }:
let
  port = 9999;
in
{
  services.nginx.virtualHosts.${config.myOptions.local.virtualHosts.arbtt}.locations."/" = {
    proxyPass = "http://localhost:${toString port}";
    index = "index.html";
  };
}
