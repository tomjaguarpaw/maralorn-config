{
  config,
  lib,
  pkgs,
  ...
}:
let
  sourceDirectories = [
    "/disk/persist/etc/ssh"
    "/disk/persist/machine-id"
    "/disk/persist/var/lib/nixos"
    "/disk/persist/var/lib/acme"
    "/disk/persist/root/.ssh"
    "/disk/persist/var/lib/kanidm/backups"
    "/disk/persist/var/lib/outline"
    "/disk/persist/var/lib/audiobookshelf"
    "/disk/persist/var/lib/grocy"
    "/disk/persist/var/lib/jellyfin"
    "/disk/persist/var/www/rss"
    "/disk/persist/var/lib/private/gitea-runner/athene"
    "/disk/persist/var/lib/private/gitea-runner/forgejo-runner-key"
    "/disk/persist/home-assistant"
    "/disk/persist/media"
    "/disk/persist/syncthing"
    "/disk/persist/home/maralorn/.kodi"
    "/disk/persist/home/maralorn/.config/gomuks"
    "/disk/persist/home/maralorn/.local/share/gomuks"
  ];

  # Every persisted path that is not in sourceDirectories, with the reason. The assertion below
  # fails the build if a persisted path appears in neither list, so adding a stateful service to
  # athene forces a backup decision here instead of being noticed years later.
  deliberatelyUnbacked = {
    "/disk/persist/etc/NetworkManager/system-connections" =
      "NetworkManager does not run on athene; the entry comes from the shared impermanent role";
    "/disk/persist/var/lib/bluetooth" =
      "no bluetooth on athene; likewise from the shared impermanent role";
    "/disk/persist/var/lib/postgresql" = "dumped logically via postgresql_databases";
    "/disk/persist/var/db/mongodb" = "dumped logically via mongodb_databases";
    "/disk/persist/var/lib/mysql" = "dumped logically via mariadb_databases";
    "/disk/persist/var/lib/private/nixpkgs-bot" =
      "state.sqlite is dumped via sqlite_databases; the rest is a nixpkgs clone";
    "/disk/persist/var/lib/kanidm" = "covered by the online_backup dumps under backups/";
    "/disk/persist/var/lib/prometheus2" = "no Prometheus history wanted (user, 2026-09-04)";
    "/disk/persist/var/lib/rss-bridge" = "cache";
    "/disk/persist/var/lib/private/five-e-tools" = "downloaded static content";
    "/disk/persist/root/.config/borg" = "key material, and useless inside the repository it unlocks";
    "/disk/persist/etc/cryptsetup-keys.d" =
      "LUKS keyslot key for kexec; must not leave the encrypted disk";
  };

  # Scope note: this checks only the system-level persist lists. The per-user list in
  # nixos/roles/impermanent/user-dirs.nix is shared across all impermanent hosts and is out of
  # scope wholesale; media lives under /disk/persist/media, listed in sourceDirectories
  # above.
  snapshoted = config.environment.persistence.snapshoted;
  persistedPaths =
    map (d: "${d.persistentStoragePath}${d.directory}") snapshoted.directories
    ++ map (f: "${f.persistentStoragePath}${f.file}") snapshoted.files
    ++ [
      "/disk/persist/home-assistant" # written directly, outside impermanence
      "/disk/persist/machine-id"
    ];
  unaccountedPaths = lib.subtractLists (
    sourceDirectories ++ lib.attrNames deliberatelyUnbacked
  ) persistedPaths;
in
{
  environment.persistence = {
    unsnapshoted.directories = [ "/root/.cache/borg" ];
    snapshoted.directories = [ "/root/.config/borg" ];
  };

  assertions = [
    {
      assertion = unaccountedPaths == [ ];
      message = ''
        athene persists ${toString unaccountedPaths}, which nixos/roles/athene/backup.nix lists
        neither in sourceDirectories nor in deliberatelyUnbacked. Add it to one of them.
      '';
    }
  ];

  services.borgmatic = {
    enable = true;
    configurations.athene = {
      source_directories = sourceDirectories;
      btrfs.btrfs_command = lib.getExe pkgs.btrfs-progs;
      exclude_patterns = [
        # Dumped via sqlite_databases below.
        "/disk/persist/home-assistant/home-assistant_v2.db*"
        "/disk/persist/var/lib/audiobookshelf/config/absdatabase.sqlite*"
        "/disk/persist/var/lib/grocy/grocy.db*"
        "/disk/persist/var/lib/jellyfin/data/jellyfin.db*"

        # Downloaded again by the service.
        "/disk/persist/var/lib/jellyfin/metadata"
      ];
      repositories = [
        {
          path = "ssh://maralorn@backup-server-alpha/srv/cube/maralorn/athene-borg-repo";
          label = "backup-server-alpha";
        }
      ];
      encryption_passphrase = "{credential file ${config.age.secrets.borg-passphrase-athene-backup-server-alpha.path}}";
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
      mariadb_databases = [ { name = "all"; } ];
      mongodb_databases = [
        {
          name = "all";
          mongodump_command = "${pkgs.mongodb-tools}/bin/mongodump";
          mongorestore_command = "${pkgs.mongodb-tools}/bin/mongorestore";
        }
      ];
      sqlite_databases = [
        {
          name = "nixpkgs-bot";
          path = "/var/lib/private/nixpkgs-bot/state.sqlite";
        }
        {
          name = "home-assistant";
          path = "/disk/persist/home-assistant/home-assistant_v2.db";
        }
        {
          name = "audiobookshelf";
          path = "/disk/persist/var/lib/audiobookshelf/config/absdatabase.sqlite";
        }
        {
          name = "grocy";
          path = "/disk/persist/var/lib/grocy/grocy.db";
        }
        {
          name = "jellyfin";
          path = "/disk/persist/var/lib/jellyfin/data/jellyfin.db";
        }
      ];
    };
  };

  # sqlite3 .dump must create state.sqlite-shm inside nixpkgs-bot's DynamicUser StateDirectory,
  # which is 0700 and owned by a transient uid; upstream's bounding set lets root only read there.
  # Deleting the btrfs hook's snapshot (BTRFS_IOC_SNAP_DESTROY) needs CAP_SYS_ADMIN.
  systemd.services.borgmatic.serviceConfig.CapabilityBoundingSet =
    lib.mkForce "CAP_DAC_READ_SEARCH CAP_NET_RAW CAP_SETUID CAP_SETGID CAP_DAC_OVERRIDE CAP_SYS_ADMIN";
}
