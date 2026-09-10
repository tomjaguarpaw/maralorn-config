{ pkgs, ... }:
let
  adminCreds = pkgs.privateValue {
    adminpass = "";
    dbpass = "";
    adminuser = "";
  } "nextcloud-admin";
  nextcloudConf = hostname: {
    enable = true;
    hostName = hostname;
    package = pkgs.nextcloud33;
    maxUploadSize = "10g";
    # Enable HTTPS mode for proper headers (including HSTS)
    https = true;
    caching = {
      redis = true;
      apcu = false;
      memcached = false;
    };
    settings = {
      default_phone_region = "DE";
      # Schedule heavy maintenance tasks for 4 AM
      maintenance_window_start = 4;
    };
    config = {
      dbtype = "pgsql";
      adminuser = "maralorn";
      adminpassFile = builtins.toFile "nextcloud-adminpass" adminCreds.adminpass;
    };
    # Fix PHP OPcache warnings - increase from nixpkgs defaults
    phpOptions = {
      "opcache.interned_strings_buffer" = "16"; # Default is 8
      "opcache.memory_consumption" = "256"; # Default is 128
      "opcache.max_accelerated_files" = "20000"; # Default is 10000
    };
    autoUpdateApps = {
      enable = true;
      startAt = "20:30";
    };
  };
  mainHostName = "cloud.maralorn.de";
in
{
  systemd.services.nextcloud-setup = {
    requires = [
      "postgresql.service"
      "redis.service"
    ];
    after = [
      "postgresql.service"
      "redis.service"
    ];
  };
  services = {
    redis.servers."".enable = true;
    nextcloud = nextcloudConf mainHostName;
    postgresql.ensureDatabases = [ "nextcloud" ];
  };
  users.users.nextcloud.extraGroups = [ "nginx" ];
}
