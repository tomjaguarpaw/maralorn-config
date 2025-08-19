{ config, lib, ... }:
let
  interface = "wg-mesh";
  inherit (config.networking) hostName;
  inherit (config.myOptions.global) vpnPeers;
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

    }
    // lib.optionalAttrs (endpoint != null) { endpoint = "${endpoint}:${toString port}"; };
in
{
  myOptions.global.vpnPeers = builtins.mapAttrs (_: mkPeer) {
    athene = {
      pubkey = "atheMO5T0C1EHJGgXaR9EUIf93idHUEIIF2HC1/pBRk=";
      endpoint = "athene.maralorn.de";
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
  };
  services.wgautomesh = {
    enable = true;
    gossipSecretFile = config.age.secrets."wg/gossip-secret".path;
    settings = {
      inherit interface;
      peers = lib.pipe vpnPeers [
        (hosts: builtins.removeAttrs hosts [ hostName ])
        builtins.attrValues
        (map (x: builtins.removeAttrs x [ "port" ]))
      ];
    };
  };

  networking.firewall = {
    allowedUDPPorts = [ vpnPeers.${hostName}.port ];
    extraInputRules = ''
      meta iifname wg-mesh accept comment "wireguard vpn"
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
    };
    networks.${interface} = {
      matchConfig.Name = interface;
      address = [ "${vpnPeers.${hostName}.address}/24" ];
    };
  };
  environment = lib.mkIf config.has-persistence {
    persistence.unsnapshoted.directories = [ "/var/lib/private/wgautomesh" ];
  };
}
