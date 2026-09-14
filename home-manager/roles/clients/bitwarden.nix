{
  pkgs,
  lib,
  config,
  mylib,
  ...
}:
let
  restartSec = 5;
  jsonFormat = pkgs.formats.json { };
  packages = rec {
    rofi-rbw = pkgs.rofi-rbw.override { waylandSupport = true; };
    ssh-rbw-pubkey = pkgs.writeShellScriptBin "ssh-rbw-pubkey" ''
      file=$(mktemp)
      ${lib.getExe ssh-rbw-privkey} "$1" > $file
      ssh-keygen -y -f $file
      rm $file
    '';
    ssh-rbw-privkey = pkgs.writeShellScriptBin "ssh-rbw-privkey" ''
      ${lib.getExe config.programs.rbw.package} get --folder ssh "$1"
    '';
    ssh-rbw-gen = pkgs.writeShellScriptBin "ssh-rbw-gen" ''
      ssh-keygen -ted25519 -C "maralorn.$1@pantheon"
    '';
    ssh-rbw-add = pkgs.writeShellScriptBin "ssh-rbw-add" ''
      ssh-add <(${lib.getExe ssh-rbw-privkey} "$1")
    '';
    unlock-keys = pkgs.writeShellScriptBin "unlock-keys" ''
      set -ex
      ${lib.getBin pkgs.dbus}/bin/dbus-update-activation-environment --systemd SSH_AUTH_SOCK
      export DISPLAY=":0"
      echo "Ensuring unlock …"
      killall rbw-agent || true
      rbw unlock

      echo "Loading keys …"
      ${lib.getExe ssh-rbw-add} code
      ${lib.getExe ssh-rbw-add} signing
      ${lib.getExe ssh-rbw-add} login
    '';
  };
in
{
  status-script.env = [ config.programs.rbw.package ];
  home.packages = builtins.attrValues packages;
  programs.rbw.enable = true;
  xdg.configFile."rbw/config.json".source = jsonFormat.generate "rbw-config.json" {
    email = "bitwarden@maralorn.de";
    base_url = "https://bitwarden.darmstadt.ccc.de";
    lock_timeout = 86400; # One day
    pinentry = lib.getExe pkgs.pinentry-gtk2;
  };
  systemd.user.services.rbw-agent = {
    Service = {
      ExecStart = lib.getExe packages.unlock-keys;
      Type = "forking";
      Environment = "PATH=${
        lib.makeBinPath [
          config.programs.rbw.package
          pkgs.pinentry-gtk2
          pkgs.coreutils
          pkgs.psmisc
          pkgs.openssh
        ]
      }";
      Restart = "on-failure";
      RestartSec = restartSec;
    };
    Unit = {
      Description = "Start rbw-agent and load ssh-keys";
      After = [ "graphical-session.target" ];
      StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
    Install.WantedBy = [ "niri.service" ];
  };
}
