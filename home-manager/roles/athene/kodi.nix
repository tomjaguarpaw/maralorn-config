{ pkgs, ... }:
{
  programs.kodi = {
    enable = true;
    package = pkgs.kodi-wayland;
    settings.jsonrpc.tcpport = "9091";
    sources.video = {
      default = "";
      source = [
        {
          name = "Video";
          path = "/disk/persist/video/";
          allowsharing = "true";
        }
      ];
    };
  };
}
