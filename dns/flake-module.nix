{ inputs, ... }:
{
  perSystem =
    { pkgs, lib, ... }:
    let
      inherit (inputs.self.nixosConfigurations.hera.config.myOptions) global;
      creds = pkgs.writeText "dnscontrol-creds.json" (
        builtins.toJSON {
          inwx = {
            TYPE = "INWX";
            username = "maralorn";
            password = "$INWX_PASSWORD";
            totp = "$INWX_TOTP";
          };
          none.TYPE = "NONE";
        }
      );
      zone = pkgs.linkFarm "dnsconfig" {
        "dnsconfig.js" = ./dnsconfig.js;
        "network.json" = pkgs.writeText "network.json" (
          builtins.toJSON {
            inherit (global) publicAliases;
            inherit (global.publicHosts) hera;
            vpnOnlyAAAA = lib.concatMapAttrs (
              host: names:
              lib.genAttrs ([ "${host}.vpn" ] ++ lib.subtractLists global.publicAliases.${host} names) (
                _: global.vpnPeers.${host}.address6
              )
            ) (lib.getAttrs [ "athene" "hera" ] global.aliases);
          }
        );
      };
    in
    {
      checks.dnsconfig = pkgs.runCommand "dnsconfig" { } ''
        ${lib.getExe pkgs.dnscontrol} print-ir --pretty --config ${zone}/dnsconfig.js --out $out
      '';
      apps.dns = {
        program = pkgs.writeShellApplication {
          name = "dns";
          runtimeInputs = [ pkgs.dnscontrol ];
          text = ''
            login() {
              INWX_PASSWORD=$(rbw get inwx maralorn)
              INWX_TOTP=$(rbw code inwx maralorn)
              export INWX_PASSWORD INWX_TOTP
            }
            action=''${1:-}
            shift || true
            case "$action" in
              get-zones) login; exec dnscontrol get-zones --creds ${creds} "$@" inwx maralorn.de ;;
              preview|push) login; exec dnscontrol "$action" --creds ${creds} --config ${zone}/dnsconfig.js "$@" ;;
              *) echo "usage: dns get-zones|preview|push [dnscontrol options]" >&2; exit 1 ;;
            esac
          '';
        };
        meta.description = "Sync the maralorn.de zone with INWX";
      };
    };
}
