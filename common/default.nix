{ config, lib, ... }:
{

  options.m-0 =
    let
      inherit (lib) mkOption types;
    in
    {
      prefix = mkOption {
        default = "2a02:c207:3002:7584";
        type = types.str;
        description = "External ipv6 prefix";
      };
      hyprland = mkOption {
        default = true;
        type = types.bool;
      };
      headscaleIPs = mkOption {
        type = types.listOf types.str;
        default = [
          "100.64.7.0/24"
          "fd7a:115c:a1e0:77::/64"
        ];
        description = "Internal headscale ips";
      };
      virtualHosts = mkOption {
        type = types.attrs;
        description = "available aliases on this machine";
      };
      hosts = mkOption {
        type = types.attrs;
        description = "hosts";
        default = {
          hera = {
            AAAA = "${config.m-0.prefix}::1";
            A = "213.136.94.190";
          };

          # generate with:
          # (echo '{' && tailscale status -json | jq -r '.Self,.Peer[] | .DNSName[:-11] + " = { A = \"" + .TailscaleIPs[0] + "\"; AAAA = \"" + .TailscaleIPs[1] + "\";};"' | sort && echo '}') > common/tailscale.nix
          tailscale = import ./tailscale.nix;
          publicAliases = {
            athene = [
              "home"
              "athene.id"
              "notes"
            ];
            hera = [
              "blog"
              "cloud"
              "code"
              "lists"
              "matrix"
              "rpg"
              "hera.id"
            ];
          };
          aliases = {
            hera = [
              "analytics"
              "blog"
              "cloud"
              "code"
              "lists"
              "matrix"
              "rpg"
              "rspamd"
              "hera.id"
            ];
            athene = [
              "5e"
              "alerts"
              "athene.id"
              "cache"
              "firefox-sync"
              "graphs"
              "grist"
              "home"
              "monitoring"
              "notes"
              "rss"
              "rss-bridge"
              "rss-intern"
              "syncthing-athene"
            ];
            zeus = [ "syncthing-zeus" ];
            hephaistos = [
              "syncthing-hephaistos"
              "arbtt"
            ];
          };
        };
      };
    };
}
