_: {
  perSystem =
    { pkgs, ... }:
    let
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
    in
    {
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
              *) echo "usage: dns get-zones [dnscontrol options]" >&2; exit 1 ;;
            esac
          '';
        };
        meta.description = "Sync the maralorn.de zone with INWX";
      };
    };
}
