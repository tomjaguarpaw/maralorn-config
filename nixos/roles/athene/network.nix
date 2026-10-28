{
  networking = {
    domain = "fritz.box";
    firewall.allowedTCPPorts = [
      80
      443
    ];
  };

  systemd.network.networks."10-lan" = {
    matchConfig.Name = "enp1s0 wlo1";
    ipv6AcceptRAConfig.Token = "static:::1";
    networkConfig.DHCP = "ipv4";
  };
}
