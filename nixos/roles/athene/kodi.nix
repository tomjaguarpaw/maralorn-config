{ config, lib, ... }:
{
  environment.persistence.snapshoted.users.maralorn.directories = [ ".kodi" ];
  services.cage = {
    enable = true;
    user = "maralorn";
    program = lib.getExe' config.home-manager.users.maralorn.programs.kodi.package "kodi-standalone";
    environment.XDG_SESSION_TYPE = "wayland";
  };
  networking.firewall.interfaces.enp1s0.allowedTCPPorts = [
    8081 # Kodi web server / JSON-RPC over HTTP
    9091 # Kodi JSON-RPC over TCP
  ];
}
