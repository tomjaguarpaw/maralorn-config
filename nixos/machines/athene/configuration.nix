flake-inputs:
{ pkgs, mylib, ... }:
{
  imports = [
    (flake-inputs.secrets.lib.vpn "athene")
    "${flake-inputs.nixos-hardware}/common/gpu/intel/jasper-lake"
  ]
  ++ mylib.nixFromDirs [
    ../../roles/athene
    ../../roles/all
    ../../roles/impermanent
    ../../roles/servers
    ../../roles/metal
  ];

  systemd.tmpfiles.rules = [
    "d /backup 700 borg borg - -" # revival planned in .agents/queue/athene-usb-pool.md, once the USB enclosure's cable arrives
    "d /home/maralorn/.config 700 maralorn users - -"
    "z / 755 - - - -"
    "Z /home/maralorn - maralorn users - -"
    "d /disk/volatile/maralorn 700 maralorn users - -"
    "d /tmp/scans/scans 777 ftp ftp - -"
    "L /home/maralorn/media - - - - /disk/persist/media/maralorn"
  ];

  networking = {
    hostName = "athene";
    hostId = "33ca7d62";
  };

  hardware.intelgpu.computeRuntime = "legacy";

  myOptions.local.syncthing = {
    root = "/disk/persist/media/maralorn";
    versioning = {
      type = "staggered";
      params = {
        cleanInterval = "3600";
        maxAge = "7776000";
      };
    };
  };

  services = {
    borgbackup.repos.hera = {
      path = "/backup/hera-borg-repo";
      authorizedKeys = pkgs.privateValue "backup-ssh-keys";
    };
    btrfs.autoScrub.enable = true;
    fstrim.enable = true;
    syncthing = {
      dataDir = "/disk/persist/media/maralorn";
      configDir = "/disk/persist/syncthing";
    };
    snapper = {
      configs.persist = {
        SUBVOLUME = "/disk/persist";
        TIMELINE_MIN_AGE = "3600";
        TIMELINE_LIMIT_WEEKLY = "4";
        TIMELINE_LIMIT_MONTHLY = "1";
        TIMELINE_LIMIT_YEARLY = "0";
        TIMELINE_CREATE = true;
        TIMELINE_CLEANUP = true;
      };
      cleanupInterval = "15m";
      snapshotInterval = "*:00/3:00";
    };
  };

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "21.11"; # Did you read the comment?
}
