{ config, lib, ... }:
let
  inherit (config.networking) hostName;
  inherit (config.myOptions.global) aliases publicHosts vpnPeers;
  inherit (lib) mkOption types;
in
{
  options.myOptions = {
    # local options are different on each host
    local.virtualHosts = mkOption {
      type = types.attrs;
      description = "available aliases on this machine";
    };
    # global options are the same on all hosts
    global = {
      vpnPeers = mkOption {
        type = types.attrs;
        description = "all vpn hosts";
      };
      prefix = mkOption {
        default = "2a02:c207:3002:7584";
        type = types.str;
        description = "external ipv6 prefix";
      };
      publicHosts = mkOption {
        type = types.attrs;
        description = "all public hosts";
      };
      publicAliases = mkOption {
        type = types.attrs;
        description = "all public aliases (has to be subset of aliases)";
      };
      aliases = mkOption {
        type = types.attrs;
        description = "all aliases (hosts need to vpnPeers)";
      };
    };
  };
  config = {
    myOptions = {
      global = {
        publicHosts = {
          hera = {
            AAAA = "${config.myOptions.global.prefix}::1";
            A = "213.136.94.190";
          };
          "athene.local" = {
            AAAA = "fd00:77::1";
            A = "192.168.178.2";
          };
        };
        publicAliases = {
          athene = [
            "home"
            "athene.id"
            "habitica"
            "notes"
            "books"
            "rss"
            "mq"
            "grocy"
            "jellyfin"
          ];
          hera = [
            "blog"
            "cloud"
            "code"
            "lists"
            "matrix"
            "matrix-rtc"
            "ntfy"
            "rpg"
            "hera.id"
          ];
        };
        aliases = {
          hera = [
            "blog"
            "cloud"
            "code"
            "lists"
            "matrix"
            "matrix-rtc"
            "ntfy"
            "rpg"
            "rspamd"
            "synapse-admin"
            "hera.id"
          ];
          athene = [
            "5e"
            "ai"
            "alerts"
            "athene.id"
            "books"
            "cache"
            "firefox-sync"
            "gomuks"
            "graphs"
            "grist"
            "grocy"
            "habitica"
            "habitica-hook"
            "home"
            "inbox"
            "jellyfin"
            "monitoring"
            "mq"
            "notes"
            "rss"
            "rss-bridge"
            "rss-intern"
            "syncthing-athene"
          ];
          zeus = [
            "llama"
            "syncthing-zeus"
          ];
          hephaistos = [
            "syncthing-hephaistos"
            "arbtt"
          ];
        };
      };

      local.virtualHosts = lib.genAttrs (aliases.${hostName} or [ ]) (name: "${name}.maralorn.de");
    };
    networking = {
      resolvconf.dnsExtensionMechanism = false; # this breaks dnssec but is necessary for certain bad-behaved hotspots
      firewall = {
        enable = true; # It’s the default, but better make sure.
        allowPing = true; # It’s the default, but better make sure.
      };
      nftables.enable = true;
      useNetworkd = true;
      useDHCP = false; # enabled per interface
      hosts =
        let
          replaceLocalHost =
            host: ips:
            if host == hostName then
              {
                AAAA = "::1";
                A = "127.0.0.1";
              }
            else
              ips;
        in
        lib.zipAttrs (
          lib.mapAttrsToList (host: ips: {
            ${(replaceLocalHost host ips).AAAA or null} = "${host}.maralorn.de";
            ${(replaceLocalHost host ips).A or null} = "${host}.maralorn.de";
          }) publicHosts
          ++ lib.mapAttrsToList (
            host:
            { address, address6, ... }:
            let
              ips = replaceLocalHost host {
                A = address;
                AAAA = address6;
              };
              mkHost = name: "${name} ${name}.maralorn.de";
              name = "${host} ${host}.vpn.maralorn.de ${
                lib.concatMapStringsSep " " mkHost aliases.${host} or [ ]
              }";
            in
            {
              ${ips.A} = name;
              ${ips.AAAA} = name;
            }
          ) vpnPeers
        );
    };
    systemd.network.wait-online.anyInterface = true;
  };
}
