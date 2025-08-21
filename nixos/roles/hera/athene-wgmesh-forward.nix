{
  config,
  pkgs,
  lib,
  ...
}:
let
  inherit (config.myOptions.global.vpnPeers.athene) port;
  host = "athene.maralorn.de";
  stateFile = "/run/athene-wgmesh-forward.ipv6";
in
{
  systemd = {
    services = {
      athene-wgmesh-forward = {
        description = "Forward IPv4 UDP traffic on port ${toString port} to IPv6 ${host}:${toString port} (socat)";
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        script = "exec ${lib.getExe pkgs.socat} UDP4-LISTEN:${toString port},fork,reuseaddr UDP6:[${host}]:${toString port}";
        serviceConfig.DynamicUser = true;
        wantedBy = [ "multi-user.target" ];
      };

      # Periodic check: restart forwarder if AAAA changed (so socat re-resolves)
      athene-wgmesh-forward-check = {
        description = "Check IPv6 of ${host} and restart athene-wgmesh-forward if it changed";
        script = ''
          set -eu
          ADDR="$(${lib.getExe pkgs.getent} ahosts "${host}" | ${lib.getExe pkgs.gawk} '$1 ~ /:/ {print $1; exit}')"
          [ -z "$ADDR" ] && exit 0
          if [ ! -f "${stateFile}" ] || [ "$(cat "${stateFile}")" != "$ADDR" ]; then
            echo "$ADDR" > "${stateFile}"
            ${lib.getBin pkgs.systemd}/bin/systemctl restart athene-wgmesh-forward.service || true
          fi
        '';
        serviceConfig.Type = "oneshot";
      };
    };
    timers.athene-wgmesh-forward-check = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "5m";
        OnUnitActiveSec = "5m";
      };
    };
  };

  networking.firewall.allowedUDPPorts = lib.mkAfter [ port ];
}
