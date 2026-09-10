{
  config,
  lib,
  pkgs,
  ...
}:
{
  systemd = {
    services = {
      night-routines = {
        script =
          let
            start = "${pkgs.systemd}/bin/systemctl start";
          in
          ''
            set -x
            set +e
            ${start} synapse-cleanup
            ${start} nix-gc
            ${start} nix-optimise
            ${start} borgmatic
          '';
        serviceConfig = {
          Type = "oneshot";
        };
        startAt = "03:00";
      };
      borgmatic.serviceConfig.ExecStartPre = lib.mkForce [ "" ]; # drop the packaged unit's sleep 1m; the empty string is what renders the resetting `ExecStartPre=` into the drop-in
    };
    timers.borgmatic.wantedBy = lib.mkForce [ ]; # disarm the module's own timer trigger; night-routines is the only trigger
  };
  nix = {
    optimise.automatic = false; # Triggered manually above
    gc = {
      automatic = false; # Triggered manually above
      options = "-d";
    };
  };
  services.borgmatic = {
    enable = true;
    configurations.hera = {
      source_directories = [
        "/media"
        "/var/lib/acme"
        "/var/lib/forgejo"
        "/var/lib/mailman"
        "/var/lib/mailman-web"
        "/var/lib/matrix-synapse"
        "/var/lib/nextcloud"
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
      archive_name_format = "borgmatic-{hostname}-{now}";
      compression = "auto,zstd,5";
      keep_daily = 28;
      keep_weekly = 48;
      keep_monthly = -1;
      skip_actions = [ "check" ];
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
