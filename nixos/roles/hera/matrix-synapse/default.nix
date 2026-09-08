{
  pkgs,
  config,
  ...
}:
let
  server_name = "maralorn.de";
  hostName = "matrix.${server_name}";
in
{
  environment.systemPackages = [ pkgs.rust-synapse-compress-state ];
  systemd.services = {
    matrix-synapse.serviceConfig.LimitNOFILE = 4096;
    synapse-cleanup.serviceConfig = {
      ExecStart = pkgs.writers.writeHaskell "synapse-cleanup" {
        libraries = builtins.attrValues pkgs.myHaskellScriptPackages;
      } (builtins.readFile ./synapse-cleanup.hs);
      User = "matrix-synapse";
      Type = "oneshot";
    };
  };
  services = {
    synapse-auto-compressor = {
      enable = true;
      startAt = "daily";
    };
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
      settings =
        let
          server-secrets = pkgs.privateValue {
            registration_shared_secret = "";
            macaroon_secret_key = "";
          } "matrix/server-secrets";
        in
        server-secrets
        // {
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
          logConfig = ''
            version: 1

            formatters:
              journal_fmt:
                format: '%(name)s: [%(request)s] %(message)s'

            filters:
              context:
                (): synapse.util.logcontext.LoggingContextFilter
                request: ""

            handlers:
              journal:
                class: systemd.journal.JournalHandler
                formatter: journal_fmt
                filters: [context]
                SYSLOG_IDENTIFIER: synapse

            disable_existing_loggers: True

            loggers:
              synapse:
                level: WARN
              synapse.storage.SQL:
                level: WARN

            root:
              level: WARN
              handlers: [journal]
          '';
          report_stats = true;
          listeners = [
            {
              type = "metrics";
              port = 9148;
              bind_addresses = [ "${config.myOptions.global.vpnPeers.hera.address}" ];
              resources = [ ];
              tls = false;
            }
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
          ];
        };
    };
  };
}
