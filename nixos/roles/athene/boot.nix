{
  config,
  lib,
  pkgs,
  ...
}:
let
  secretsPath = "/etc/wpa_supplicant/initrd-secrets";
  wifiDevice = "sys-subsystem-net-devices-wlo1.device";
  wpaSupplicant = lib.getExe' pkgs.wpa_supplicant "wpa_supplicant";
in
{
  myOptions.server.initrd-ssh = {
    networkingModules = [
      "r8169"
      "iwlwifi"
      "iwlmvm"
    ];
    key = "/disk/persist/boot-ssh-key";
  };

  environment.persistence.snapshoted.directories = [
    {
      directory = "/etc/cryptsetup-keys.d";
      mode = "0700";
    }
  ];

  boot.initrd = {
    availableKernelModules = [
      "ccm"
      "cmac"
      "gcm"
    ];
    # Not in /run/agenix: the initrd /run survives into stage 2, where agenix wants to symlink it.
    secrets.${secretsPath} = config.age.secrets."wifi-secrets".path;
    systemd = {
      contents."/etc/wpa_supplicant/initrd.conf".text =
        builtins.replaceStrings [ config.networking.wireless.secretsFile ] [ secretsPath ]
          config.environment.etc."wpa_supplicant/nixos.conf".text;
      storePaths = [ wpaSupplicant ];
      services.wpa_supplicant = {
        description = "WPA Supplicant in the initrd";
        wantedBy = [ "initrd.target" ];
        bindsTo = [ wifiDevice ];
        after = [
          wifiDevice
          "initrd-nixos-copy-secrets.service"
        ];
        before = [
          "network.target"
          "shutdown.target"
        ];
        conflicts = [ "shutdown.target" ];
        unitConfig.DefaultDependencies = false;
        serviceConfig = {
          ExecStart = "${wpaSupplicant} -i wlo1 -D nl80211 -c /etc/wpa_supplicant/initrd.conf";
          Restart = "on-failure";
        };
      };
    };
  };
}
