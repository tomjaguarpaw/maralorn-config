{ mylib, ... }:
{
  boot.kernelParams = [ "mitigations=off" ];
  # Powers the system off on s2idle wake: https://github.com/NixOS/nixpkgs/issues/577729
  boot.blacklistedKernelModules = [ "tiny_power_button" ];
  console.keyMap = "neo";
  services = {
    fwupd.enable = true;
    upower.enable = true;
    fstrim.enable = true;
  };
  systemd.services.fwupd-refresh =
    let
      restartSec = 30;
    in
    {
      serviceConfig = {
        Restart = "on-failure";
        RestartSec = restartSec;
      };
      unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
}
