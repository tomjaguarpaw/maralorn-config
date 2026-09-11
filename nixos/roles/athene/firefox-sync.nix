{ pkgs, config, ... }:
{
  environment.persistence.snapshoted.directories = [ "/var/lib/mysql" ];

  systemd = {
    # The datadir used to be tmpfs, where mysql_install_db finished in a second. On btrfs it needs
    # minutes and ran into systemd's 90s default, which SIGTERMs it mid-init; the half-written
    # datadir then satisfies the module's `test -e /var/lib/mysql/mysql` guard forever.
    services.mysql.serviceConfig.TimeoutStartSec = "30min";
    # InnoDB does small random writes with fsync, which copy-on-write turns into fragmentation.
    # Only inherited by files created afterwards, so it has to be set before the datadir is filled.
    tmpfiles.rules = [
      "d /disk/persist/var/lib/mysql 0700 mysql mysql - -"
      "h /disk/persist/var/lib/mysql - - - - +C"
    ];
  };

  services = {
    mysql = {
      enable = true;
      package = pkgs.mariadb;
    };

    firefox-syncserver = {
      enable = true;
      secrets = config.age.secrets.firefox-syncserver-secrets.path;
      database = {
        name = "firefox_syncserver";
        createLocally = true;
      };
      settings.port = 5259;
      singleNode = {
        enable = true;
        hostname = config.myOptions.local.virtualHosts.firefox-sync;
        capacity = 1;
        enableTLS = true;
        enableNginx = true;
      };
    };
  };
}
