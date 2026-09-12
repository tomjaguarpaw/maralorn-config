{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.myOptions.global) publicHosts;
  ndisc6 = lib.getExe' pkgs.ndisc6 "ndisc6";
  solicit = target: "-${ndisc6} -s ${publicHosts.hera.AAAA} ${target} ens18";
in
{
  systemd.services.v6-neighbour-beacon = {
    description = "Seed the Contabo router's neighbour cache from hera's GUA; it otherwise evicts the entry and blackholes inbound IPv6";
    startAt = "*:*:0/30";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = map solicit [
        "fe80::1"
        "fe80::2dc:ff:fe00:2"
      ];
      DynamicUser = true;
      AmbientCapabilities = [ "CAP_NET_RAW" ];
      CapabilityBoundingSet = [ "CAP_NET_RAW" ];
    };
  };
  systemd.timers.v6-neighbour-beacon.timerConfig.AccuracySec = "1s";
}
