{ config, pkgs, ... }:
{
  age.secrets."wifi-secrets".owner = "wpa_supplicant";

  networking = {
    domain = "fritz.box";
    firewall.allowedTCPPorts = [
      80
      443
    ];
    wireless = {
      enable = true;
      secretsFile = config.age.secrets."wifi-secrets".path;
      networks.${pkgs.privateValue "wifi-ssid"}.pskRaw = "ext:psk_home";
    };
  };

  systemd.network.networks."10-lan" = {
    matchConfig.Name = "enp1s0 wlo1";
    ipv6AcceptRAConfig.Token = "static:::1";
    networkConfig.DHCP = "ipv4";
  };
}
