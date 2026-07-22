{ mylib, ... }:
{
  boot.kernelParams = [ "mitigations=off" ];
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
