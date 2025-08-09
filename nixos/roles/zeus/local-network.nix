{
  networking = {
    domain = "fritz.box";
    networkmanager.enable = false;
    interfaces.enp34s0.useDHCP = true;
  };
}
