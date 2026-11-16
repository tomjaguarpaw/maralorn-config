{ config, ... }:
let
  interface = "wg-hs";
  privateKey = "wg/hephaistos-hs-private-key";
in
{
  age.secrets.${privateKey}.owner = "systemd-network";

  networking.networkmanager.unmanaged = [ "interface-name:${interface}" ];

  systemd.network = {
    netdevs."50-${interface}" = {
      netdevConfig = {
        Kind = "wireguard";
        Name = interface;
        MTUBytes = "1372";
      };
      wireguardConfig = {
        PrivateKeyFile = config.age.secrets.${privateKey}.path;
        ListenPort = 51820;
        RouteTable = "main";
      };
      wireguardPeers = [
        {
          PublicKey = "LtHBu8RKw7SKOM2Dc/7BlL/f3cGHE1uHieHbJD9uhRY=";
          Endpoint = "office.heilmannsoftware.de:51820";
          AllowedIPs = [
            "192.168.0.0/16"
            "10.0.0.0/16"
            "172.22.0.0/24"
            "2a02:c98:1003::/48"
          ];
        }
      ];
    };
    networks.${interface} = {
      matchConfig.Name = interface;
      address = [
        "172.22.0.15/32"
        "2a02:c98:1003:8022::15/128"
      ];
      networkConfig.DNSDefaultRoute = false;
      dns = [ "192.168.1.254" ];
      domains = [ "heilmannsoftware.net" ];
    };
  };
}
