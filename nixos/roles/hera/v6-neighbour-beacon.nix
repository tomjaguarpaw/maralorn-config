{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.myOptions.global) publicHosts;
  ndisc6 = lib.getExe' pkgs.ndisc6 "ndisc6";
  targets = [
    "fe80::1"
    "fe80::2dc:ff:fe00:2"
  ];
in
{
  systemd.services.v6-neighbour-beacon = {
    description = "Seed the Contabo router's neighbour cache from hera's GUA; it otherwise evicts the entry and blackholes inbound IPv6";
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      ExecStart = pkgs.writeShellScript "v6-neighbour-beacon" ''
        while true; do
          for target in ${lib.escapeShellArgs targets}; do
            ${ndisc6} -s ${publicHosts.hera.AAAA} "$target" ens18 > /dev/null
          done
          sleep 5
        done
      '';
      Restart = "always";
      DynamicUser = true;
      AmbientCapabilities = [ "CAP_NET_RAW" ];
      CapabilityBoundingSet = [ "CAP_NET_RAW" ];
    };
  };
}
