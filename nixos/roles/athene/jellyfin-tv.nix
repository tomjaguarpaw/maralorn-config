{
  config,
  lib,
  pkgs,
  ...
}:
let
  stateDir = "${config.users.users.maralorn.home}/.local/share/jellyfin-desktop";
  profileDir = "${stateDir}/profiles/00000000000000000000000000000001";
  settings = builtins.toJSON {
    version = 7;
    sections.main = {
      userWebClient = "https://jellyfin.maralorn.de";
      forceAlwaysFS = true;
    };
  };
in
{
  environment.persistence.snapshoted.users.maralorn.directories = [ ".local/share/jellyfin-desktop" ];
  systemd = {
    tmpfiles.rules = [
      "d ${stateDir}/profiles 0700 maralorn users -"
      "d ${profileDir} 0700 maralorn users -"
      "f ${profileDir}/jellyfin-desktop.conf 0600 maralorn users - ${settings}"
    ];
    services.greetd = {
      after = [ "jellyfin.service" ];
      wants = [ "jellyfin.service" ];
    };
  };
  services = {
    greetd = {
      enable = true;
      settings.default_session = {
        user = "maralorn";
        command = "${lib.getExe pkgs.cage} -d -s -- ${lib.getExe pkgs.jellyfin-desktop} --fullscreen --tv";
      };
    };
    udev.extraRules = ''
      SUBSYSTEM=="input", ATTRS{name}=="ITE8708 CIR transceiver", ENV{LIBINPUT_IGNORE_DEVICE}="1"
    '';
  };
}
