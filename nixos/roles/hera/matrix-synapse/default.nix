{
  pkgs,
  lib,
  config,
  ...
}:
let
  server_name = "maralorn.de";
  hostName = "matrix.${server_name}";
  vpnAddress = config.myOptions.global.vpnPeers.hera.address;

  # Metrics listener on the VPN address, scraped by athene; see
  # nixos/roles/athene/prometheus.nix.
  metricsListener = port: {
    type = "metrics";
    inherit port;
    bind_addresses = [ vpnAddress ];
    resources = [ ];
    tls = false;
  };
in
{
  environment.systemPackages = [ pkgs.rust-synapse-compress-state ];
  systemd.services = {
    synapse-cleanup = {
      serviceConfig = {
        ExecStart = pkgs.writers.writeHaskell "synapse-cleanup" {
          libraries = builtins.attrValues pkgs.myHaskellScriptPackages;
        } (builtins.readFile ./synapse-cleanup.hs);
        User = "matrix-synapse";
        Type = "oneshot";
      };
      startAt = "02:00"; # an hour ahead of borgmatic, so the backup still sees the cleaned state
    };
  }
  //
    lib.genAttrs
      (
        [ "matrix-synapse" ]
        ++ map (name: "matrix-synapse-worker-${name}") (
          builtins.attrNames config.services.matrix-synapse.workers
        )
      )
      (_: {
        serviceConfig.LimitNOFILE = 4096;
      });
  services = {
    synapse-auto-compressor.enable = true;
    nginx.virtualHosts = {
      ${server_name}.locations = {
        "/.well-known/matrix/server".extraConfig =
          let
            server."m.server" = "${hostName}:443";
          in
          ''
            add_header Content-Type application/json;
            return 200 '${builtins.toJSON server}';
          '';
        "/.well-known/matrix/client".extraConfig =
          let
            client."m.homeserver".base_url = "https://${hostName}";
          in
          ''
            add_header Content-Type application/json;
            add_header Access-Control-Allow-Origin *;
            return 200 '${builtins.toJSON client}';
          '';
      };
      ${hostName}.locations."/" = {
        proxyPass = "http://[::1]:8008";
        extraConfig = ''
          proxy_set_header X-Forwarded-For $remote_addr;
          proxy_set_header X-Forwarded-Proto https;'';
      };
      "synapse-admin.${server_name}".root = pkgs.synapse-admin.override {
        baseUrl = "https://${hostName}";
      };
    };

    # Postgres
    postgresql = {
      enable = true;
      settings = import ./_postgres-tuning.nix;
      ensureDatabases = [ "matrix-synapse" ];
    };

    # Synapse
    matrix-synapse = {
      enable = true;
      extraConfigFiles = [ config.age.secrets.synapse-secrets.path ];
      log.root.level = "WARNING";
      settings = {
        enable_metrics = true;
        serve_server_wellknown = true;
        inherit server_name;
        public_baseurl = "https://${hostName}";
        url_preview_enabled = true;
        max_upload_size = "30M";
        media_retention.remote_media_lifetime = "30d";
        forgotten_room_retention_period = "28d";
        dynamic_thumbnails = true;
        caches = {
          global_factor = 1.0;
          cache_autotuning = {
            max_cache_memory_usage = "1G";
            target_cache_memory_usage = "768M";
            min_cache_ttl = "5m";
          };
        };
        #turn_shared_secret = config.services.coturn.static-auth-secret;
        #turn_uris = let
        #  turns = "turns:${config.services.coturn.realm}:${
        #    toString config.services.coturn.tls-listening-port
        #  }";
        #  turn = "turn:${config.services.coturn.realm}:${
        #    toString config.services.coturn.listening-port
        #  }";
        #in [
        #  "${turns}?transport=udp"
        #  "${turns}?transport=tcp"
        #  "${turn}?transport=udp"
        #  "${turn}?transport=tcp"
        #];
        #turn_user_lifetime = "24h";
        #allow_guest_access = true;
        report_stats = true;
        federation_sender_instances = [ "federation-sender" ];
        listeners = [
          (metricsListener 9148)
          {
            port = 8008;
            bind_addresses = [ "::1" ];
            resources = [
              {
                compress = false;
                names = [ "client" ];
              }
              {
                compress = false;
                names = [ "federation" ];
              }
            ];
            x_forwarded = true;
            tls = false;
          }
          {
            # Replication to the workers. services.matrix-synapse.settings.instance_map.main
            # points at this socket, but the module only adds the listener to the *default*
            # value of settings.listeners, which this list replaces.
            path = "/run/matrix-synapse/main_replication.sock";
            resources = [
              {
                compress = false;
                names = [ "replication" ];
              }
            ];
          }
        ];
      };
      configureRedisLocally = true;

      # Worker names are the systemd unit suffixes (matrix-synapse-worker-<name>.service) and
      # Synapse's worker_name. The module supports only generic_worker and media_repository;
      # outbound federation is a generic worker named in federation_sender_instances.
      workers = {
        federation-sender = {
          worker_listeners = [ (metricsListener 9149) ];
          # Synapse merges config files shallowly, replacing whole top-level sections, so this
          # replaces the shared `caches` block rather than merging into it. Without it this
          # worker would inherit main's `global_factor = 1.0` instead of upstream's default of 0.5.
          caches.global_factor = 0.5;
        };
      };
    };
  };
}
