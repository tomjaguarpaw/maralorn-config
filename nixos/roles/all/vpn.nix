{ config, lib, ... }:
let
  interface = "wg-mesh";
  port = 53077;
  inherit (config.networking) hostName;
  inherit (config.myOptions.global) vpnPeers;
  prefix = "10.0.77";
in
{
  myOptions.global.vpnPeers = {
    athene = {
      pubkey = "atheMO5T0C1EHJGgXaR9EUIf93idHUEIIF2HC1/pBRk=";
      endpoint = "hermes.maralorn.de:${toString port}";
      address = "${prefix}.1";
    };
    hephaistos = {
      pubkey = "hephOehqoB1bm3Go2mTo92fzlI133N4lxROG8X7x3Wo=";
      address = "${prefix}.2";
    };
    hera = {
      pubkey = "hera2vGWsXZTNhHB3awPvv0mrrKlg54uvLDWlyMQkEc=";
      endpoint = "hera.maralorn.de:${toString port}";
      address = "${prefix}.3";
    };
    zeus = {
      pubkey = "zeusu/Qu/8pTCi81IeCmCs7Og9CLfivqbQs+I+RELmc=";
      address = "${prefix}.4";
    };
  };
  services.wgautomesh = {
    enable = true;
    gossipSecretFile = config.age.secrets."wg/gossip-secret".path;
    settings = {
      inherit interface;
      peers = builtins.attrValues (builtins.removeAttrs vpnPeers [ hostName ]);
    };
  };

  networking.firewall = {
    allowedUDPPorts = [ port ];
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
        ListenPort = port;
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
