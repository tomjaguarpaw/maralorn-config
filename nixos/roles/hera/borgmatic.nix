{
  config,
  lib,
  pkgs,
  ...
}:
{
  systemd = {
    # 03:00 is late enough that synapse-cleanup at 02:00 is done first. The empty value resets the
    # packaged OnCalendar=daily; without it the drop-in would add a second schedule.
    timers.borgmatic.timerConfig.OnCalendar = [
      ""
      "03:00"
    ];
  };
  services.borgmatic = {
    enable = true;
    configurations.hera = {
      source_directories = [
        "/etc/machine-id"
        "/etc/ssh"
        "/media"
        "/root/.ssh"
        "/var/lib/acme"
        "/var/lib/forgejo"
        "/var/lib/mailman"
        "/var/lib/mailman-web"
        "/var/lib/matrix-synapse"
        "/var/lib/nextcloud"
        "/var/lib/nixos" # systemd's uid/gid allocation map; without it a restore onto a reinstalled hera gets the wrong owners
        "/var/lib/opendkim"
        "/var/lib/private/foundryvtt/data"
        "/var/vmail"
      ];
      exclude_patterns = [ "/var/lib/nextcloud/data/appdata_*" ];
      repositories = [
        {
          path = "ssh://maralorn@backup-server-alpha/srv/cube/maralorn/hera-borg-repo";
          label = "backup-server-alpha";
        }
      ];
      encryption_passphrase = "{credential file ${config.age.secrets.borg-passphrase-backup-server-alpha.path}}";
      archive_name_format = "borgmatic-{now}";
      compression = "auto,zstd,5";
      keep_daily = 28;
      keep_weekly = 48;
      keep_monthly = -1;
      checks = [
        {
          name = "repository";
          frequency = "1 month";
        }
        {
          name = "archives";
          frequency = "1 month";
        }
        {
          name = "spot";
          frequency = "1 month";
          count_tolerance_percentage = 10;
          data_sample_percentage = 1;
          data_tolerance_percentage = 0.5;
          xxh64sum_command = "${lib.getExe' pkgs.xxhash "xxhsum"} -H1"; # nixpkgs ships no xxh64sum symlink
        }
      ];
      postgresql_databases = [
        {
          name = "all";
          format = "plain";
          username = "postgres";
        }
        {
          name = "all";
          label = "globals";
          options = "--globals-only";
          username = "postgres";
        }
      ];
    };
  };
}
