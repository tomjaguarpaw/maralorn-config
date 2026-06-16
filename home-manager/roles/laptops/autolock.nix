{ lib, config, ... }:
{
  services.swayidle = {
    events.before-sleep = "${lib.getExe config.programs.swaylock.package} -f";
    timeouts = [
      {
        timeout = 300;
        command = "${lib.getExe config.programs.swaylock.package} -f";
      }
    ];
  };
}
