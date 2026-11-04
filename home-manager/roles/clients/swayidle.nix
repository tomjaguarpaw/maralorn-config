{
  pkgs,
  lib,
  config,
  mylib,
  ...
}:
let
  restartSec = 3;
  idle-timeout = 150;
  write-idle = pkgs.writeShellScript "write-idle" ''
    ${lib.getExe pkgs.jq} "{contents: $(${lib.getExe' pkgs.coreutils "date"} +%s -d "-${toString idle-timeout} seconds"), tag: \"Idle\"}" -n > ~/.idle_state
  '';
  write-active = pkgs.writeShellScript "write-active" ''
    ${lib.getExe pkgs.jq} "{tag:\"Active\"}" -n > ~/.idle_state
  '';
in
{
  services.swayidle = {
    enable = true;
    systemdTargets = [ "graphical-session.target" ];
    events.lock = "${lib.getExe config.programs.swaylock.package} -f";
    timeouts = [
      {
        timeout = idle-timeout;
        command = write-idle.outPath;
        resumeCommand = write-active.outPath;
      }
      {
        timeout = 600;
        command = "${lib.getBin pkgs.systemd}/bin/systemd-ac-power || ${lib.getBin pkgs.systemd}/bin/systemctl suspend";
      }
      {
        timeout = 3600;
        command = "${lib.getBin pkgs.systemd}/bin/systemctl suspend";
      }
    ];
  };
  systemd.user.services.swayidle = {
    # Restart = "always"; set in the module
    Service.RestartSec = restartSec;
    Unit.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
}
