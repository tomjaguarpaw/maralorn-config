{ config, lib, ... }:
let
  interface = "wgmesh";
  inherit (config.networking) hostName;
  inherit (config.myOptions.global) vpnPeers prefix;
  otherPeers = builtins.attrValues (builtins.removeAttrs vpnPeers [ hostName ]);
  mkPeer =
    {
      pubkey,
      endpoint ? null,
      port ? 53077,
      idx,
    }:
    {
      inherit pubkey port;
      address = "10.0.77.${toString idx}";
      address6 = "${prefix}::77:${toString idx}";
    }
    // lib.optionalAttrs (endpoint != null) { endpoint = "${endpoint}:${toString port}"; };
in
{
  age.secrets."wg/${hostName}-private-key".owner = "systemd-network";
  myOptions.global.vpnPeers = builtins.mapAttrs (_: mkPeer) {
    athene = {
      pubkey = "atheMO5T0C1EHJGgXaR9EUIf93idHUEIIF2HC1/pBRk=";
      endpoint = "athene.maralorn.de";
      port = 53078;
      idx = 1;
    };
    hephaistos = {
      pubkey = "hephOehqoB1bm3Go2mTo92fzlI133N4lxROG8X7x3Wo=";
      idx = 2;
    };
    hera = {
      pubkey = "hera2vGWsXZTNhHB3awPvv0mrrKlg54uvLDWlyMQkEc=";
      endpoint = "hera.maralorn.de";
      idx = 3;
    };
    zeus = {
      pubkey = "zeusu/Qu/8pTCi81IeCmCs7Og9CLfivqbQs+I+RELmc=";
      idx = 4;
    };
    pegasus = {
      pubkey = "XeNSvlgl64g1Buu510mxC1VGgELOydUGQ3SKICTI6gQ=";
      idx = 5;
    };
  };
  services.wgautomesh = {
    enable = true;
    gossipSecretFile = config.age.secrets."wg/gossip-secret".path;
    settings = {
      inherit interface;
      peers = map (
        x:
        builtins.removeAttrs x [
          "port"
          "address6"
        ]
      ) otherPeers;
    };
  };

  # Ensure wgautomesh only starts once the WireGuard interface exists and networking is up
  systemd.services.wgautomesh = {
    after = [
      "network-online.target"
      "sys-subsystem-net-devices-${interface}.device"
    ];
    wants = [ "network-online.target" ];
  };

  networking.firewall = {
    allowedUDPPorts = [ vpnPeers.${hostName}.port ];
    extraInputRules = ''
      meta iifname ${interface} accept comment "wireguard vpn"
    '';
    checkReversePath = "loose";
  };

  systemd.network = {
    netdevs."50-${interface}" = {
      netdevConfig = {
        Kind = "wireguard";
        Name = interface;
        MTUBytes = "1372";
      };
      wireguardConfig = {
        PrivateKeyFile = config.age.secrets."wg/${hostName}-private-key".path;
        ListenPort = vpnPeers.${hostName}.port;
      };
      wireguardPeers = map (
        {
          pubkey,
          address,
          address6,
          ...
        }:
        {
          PublicKey = pubkey;
          AllowedIPs = [
            "${address}/32"
            "${address6}/128"
          ];
        }
      ) otherPeers;
    };
    networks.${interface} = {
      matchConfig.Name = interface;
      address = [
        "${vpnPeers.${hostName}.address}/24"
        "${vpnPeers.${hostName}.address6}/112"
      ];
    };
  };
  environment = lib.mkIf config.has-persistence {
    persistence.unsnapshoted.directories = [ "/var/lib/private/wgautomesh" ];
  };
}
