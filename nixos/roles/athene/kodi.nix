{ config, lib, ... }:
let
  kodiStandalone = lib.getExe' config.home-manager.users.maralorn.programs.kodi.package "kodi-standalone";
in
{
  environment.persistence.snapshoted.users.maralorn.directories = [ ".kodi" ];
  services.greetd = {
    enable = true;
    settings = {
      initial_session = {
        user = "maralorn";
        command = kodiStandalone;
      };
      default_session.command = "${lib.getExe' config.services.greetd.package "agreety"} --cmd ${kodiStandalone}";
    };
  };
  users.users.maralorn.extraGroups = [ "input" ];
  networking.firewall.interfaces.enp1s0.allowedTCPPorts = [
    8080 # Kodi web server / JSON-RPC over HTTP
    9090 # Kodi JSON-RPC over TCP
  ];
}
