{ config, ... }:
{
  services = {
    resolved.enable = false;
    unbound = {
      resolveLocalQueries = true;
      enable = true;
      settings = {
        server = {
          access-control = [
            "127.0.0.0/8 allow"
            "::1/128 allow"
            "${config.m-0.meshHosts.hera.address}/24 allow"
          ];
          interface = [
            "lo"
            "wg-mesh"
          ];
        };
      };
    };
  };
}
