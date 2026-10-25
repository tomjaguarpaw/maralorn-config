{ config, ... }:
let
  inherit (config.myOptions.global) publicHosts;
in
{
  boot.kernel.sysctl."net.ipv6.conf.all.forwarding" = 1;
  systemd.network.networks."10-wan" = {
    matchConfig.Name = "ens18";
    address = [
      "${publicHosts.hera.A}/24"
      "${publicHosts.hera.AAAA}/128"
    ];
    routes = [
      { Gateway = "213.136.94.1"; }
      { Gateway = "fe80::1"; }
    ];
  };
  networking = {
    hostName = "hera";
    domain = "maralorn.de";
    nameservers = [
      "213.136.95.10"
      "2a02:c207::1:53"
      "2a02:c207::2:53"
    ];
    firewall.allowedTCPPorts = [ 8666 ];
  };
}
