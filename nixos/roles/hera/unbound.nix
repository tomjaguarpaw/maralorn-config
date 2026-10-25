{ config, lib, ... }:
let
  inherit (config.myOptions.global) aliases vpnPeers;
in
{
  services = {
    resolved.enable = false;
    unbound = {
      resolveLocalQueries = true;
      enable = true;
      settings.server = {
        access-control = [
          "127.0.0.0/8 allow"
          "::1/128 allow"
          "${config.myOptions.global.vpnPeers.hera.address}/24 allow"
          "${vpnPeers.hera.address6}/112 allow"
        ];
        interface = [
          "lo"
          "wgmesh"
        ];
        local-data = lib.concatLists (
          lib.mapAttrsToList (
            host:
            { address, address6, ... }:
            lib.concatMap (name: [
              ''"${name}.maralorn.de A ${address}"''
              ''"${name}.maralorn.de AAAA ${address6}"''
            ]) ([ "${host}.vpn" ] ++ aliases.${host} or [ ])
          ) vpnPeers
        );
      };

    };
  };
}
