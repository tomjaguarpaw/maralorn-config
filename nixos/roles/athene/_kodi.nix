{ config, lib, ... }:
let
  kodiStandalone = lib.getExe' config.home-manager.users.maralorn.programs.kodi.package "kodi-standalone";
in
{
  environment.persistence.snapshoted.users.maralorn.directories = [ ".kodi" ];
  services.greetd = {
    enable = true;
    settings.default_session = {
      user = "maralorn";
      command = kodiStandalone;
    };
  };
  users.users.maralorn.extraGroups = [ "input" ];
  networking.firewall.interfaces = lib.genAttrs [ "enp1s0" "wlo1" ] (_: {
    allowedTCPPorts = [
      8080 # Kodi web server / JSON-RPC over HTTP
      9090 # Kodi JSON-RPC over TCP
    ];
  });
}
