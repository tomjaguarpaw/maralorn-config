{ config, ... }:
let
  inherit (config.myOptions.local) virtualHosts;
  hostName = virtualHosts."matrix-rtc";
  sfu = "http://[::1]:${toString config.services.livekit.settings.port}";
  jwt = "http://[::1]:${toString config.services.lk-jwt-service.port}";
  proxyHeaders = ''
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_set_header X-Forwarded-For $remote_addr;
    proxy_set_header X-Forwarded-Proto https;
  '';
in
{
  services = {
    livekit = {
      enable = true;
      keyFile = config.age.secrets.livekit-secrets.path;
      settings = {
        bind_addresses = [ "::1" ];
        room = {
          auto_create = false;
          max_participants = 16;
        };
        limit.bytes_per_sec = 12500000.0;
        rtc.interfaces.includes = [ "ens18" ];
      };
    };
    lk-jwt-service = {
      enable = true;
      keyFile = config.age.secrets.livekit-secrets.path;
      livekitUrl = "wss://${hostName}/livekit/sfu";
    };
    nginx.virtualHosts.${hostName}.locations = {
      "= /".proxyPass = "${sfu}/";
      "^~ /livekit/sfu/" = {
        proxyPass = "${sfu}/";
        proxyWebsockets = true;
        extraConfig = ''
          ${proxyHeaders}
          proxy_buffering off;
          proxy_send_timeout 120s;
          proxy_read_timeout 120s;
        '';
      };
      "^~ /livekit/jwt/" = {
        proxyPass = "${jwt}/";
        extraConfig = proxyHeaders;
      };
    };
  };
  systemd.services.lk-jwt-service.environment.LIVEKIT_FULL_ACCESS_HOMESERVERS = "maralorn.de";
  networking.firewall = {
    allowedTCPPorts = [ 7881 ];
    allowedUDPPortRanges = [
      {
        from = config.services.livekit.settings.rtc.port_range_start;
        to = config.services.livekit.settings.rtc.port_range_end;
      }
    ];
  };
}
