{ config, lib, ... }:
{
  options.myOptions =
    let
      inherit (lib) mkOption types;
    in
    {
      prefix = mkOption {
        default = "2a02:c207:3002:7584";
        type = types.str;
        description = "External ipv6 prefix";
      };
      virtualHosts = mkOption {
        type = types.attrs;
        description = "available aliases on this machine";
      };
      meshHosts = mkOption {
        type = types.attrs;
        description = "available hosts";
      };
      hosts = mkOption {
        type = types.attrs;
        description = "hosts";
        default = {
          hera = {
            AAAA = "${config.myOptions.prefix}::1";
            A = "213.136.94.190";
          };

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
