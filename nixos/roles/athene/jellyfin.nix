{ config, ... }:
let
  inherit (config.myOptions.global.vpnPeers) hera;
  domain = config.myOptions.local.virtualHosts.jellyfin;
  networkXml = ''<?xml version="1.0" encoding="utf-8"?><NetworkConfiguration xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema"><LocalNetworkAddresses><string>127.0.0.1</string></LocalNetworkAddresses><KnownProxies><string>127.0.0.1</string><string>${hera.address}</string><string>${hera.address6}</string></KnownProxies></NetworkConfiguration>'';
in
{
  services = {
    jellyfin = {
      enable = true;
      hardwareAcceleration = {
        enable = true;
        type = "vaapi";
        device = "/dev/dri/renderD128";
      };
      transcoding = {
        enableHardwareEncoding = true;
        enableIntelLowPowerEncoding = true;
        hardwareDecodingCodecs = {
          h264 = true;
          hevc = true;
          hevc10bit = true;
          mpeg2 = true;
          vc1 = true;
          vp8 = true;
          vp9 = true;
        };
      };
    };
    nginx.virtualHosts.${domain}.locations."/" = {
      proxyPass = "http://127.0.0.1:8096";
      proxyWebsockets = true;
      recommendedProxySettings = true;
      extraConfig = "proxy_buffering off;";
    };
  };
  systemd.tmpfiles.rules = [
    "f ${config.services.jellyfin.configDir}/network.xml 0600 jellyfin jellyfin - ${networkXml}"
    "a+ /disk/persist - - - - group:jellyfin:--x"
    "A+ /disk/persist/video - - - - group:jellyfin:r-x,default:group:jellyfin:r-x"
  ];
  environment.persistence = {
    snapshoted.directories = [ "/var/lib/jellyfin" ];
    unsnapshoted.directories = [ "/var/cache/jellyfin" ];
  };
}
