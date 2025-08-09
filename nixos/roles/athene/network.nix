{
  networking = {
    domain = "fritz.box";
    firewall.allowedTCPPorts = [
      80
      443
    ];
    interfaces.enp1s0.useDHCP = true;
  };
}
