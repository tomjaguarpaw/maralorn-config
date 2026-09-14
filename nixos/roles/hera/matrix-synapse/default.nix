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

  # Worker HTTP listeners; nginx on this host is their only client. Each port is read here and
  # in the nginx locations below, so this binding is what keeps the two in sync.
  workerPorts = {
    federation = 8009;
    client = 8010;
    media = 8011;
  };

  httpListener = port: names: {
    inherit port;
    bind_addresses = [ "::1" ];
    resources = [
      {
        compress = false;
        inherit names;
      }
    ];
    x_forwarded = true;
    tls = false;
  };

  # docs/workers.md @ synapse 1.159.0, "### `synapse.app.generic_worker`",
  # the "Federation requests" and "Inbound federation transaction request" groups.
  # Re-check on every synapse upgrade: the list is version-specific.
  federationRoutes = [
    "^/_matrix/federation/v1/version$"
    "^/_matrix/federation/v1/event/"
    "^/_matrix/federation/v1/state/"
    "^/_matrix/federation/v1/state_ids/"
    "^/_matrix/federation/v1/backfill/"
    "^/_matrix/federation/v1/get_missing_events/"
    "^/_matrix/federation/v1/publicRooms"
    "^/_matrix/federation/v1/query/"
    "^/_matrix/federation/v1/make_join/"
    "^/_matrix/federation/v1/make_leave/"
    "^/_matrix/federation/(v1|v2)/send_join/"
    "^/_matrix/federation/(v1|v2)/send_leave/"
    "^/_matrix/federation/v1/make_knock/"
    "^/_matrix/federation/v1/send_knock/"
    "^/_matrix/federation/(v1|v2)/invite/"
    "^/_matrix/federation/v1/event_auth/"
    "^/_matrix/federation/v1/timestamp_to_event/"
    "^/_matrix/federation/v1/exchange_third_party_invite/"
    "^/_matrix/federation/v1/user/devices/"
    "^/_matrix/key/v2/query"
    "^/_matrix/federation/v1/hierarchy/"
    "^/_matrix/federation/v1/send/"
  ];

  # Same section, the "Sync requests", "Client API requests", "Admin API requests",
  # "Encryption requests", "Registration/login requests", "Event sending requests",
  # "User directory search requests" and "Unstable MSC4140 support" groups, plus the
  # pagination endpoint. The GET-only group is deliberately omitted: routing it wholesale
  # would send PUT/POST to a worker that can't serve them, and splitting by method needs
  # an nginx `if` or `map` -- not worth the shape for these cheap endpoints.
  clientRoutes = [
    "^/_matrix/client/(r0|v3)/sync$"
    # Not in the upstream route list for 1.159.0, deliberately added: Element X syncs through
    # this endpoint and nothing else. SlidingSyncRestServlet is registered unconditionally in the
    # `client` servlet group (synapse/rest/client/sync.py:1246-1249) and SlidingSyncStore is part
    # of GenericWorkerStore (synapse/app/generic_worker.py:170), so a generic worker serves it.
    # Re-check on every synapse upgrade, and revert this line first if sync misbehaves.
    "^/_matrix/client/unstable/org.matrix.simplified_msc3575/sync$"
    "^/_matrix/client/(api/v1|r0|v3)/events$"
    "^/_matrix/client/(api/v1|r0|v3)/initialSync$"
    "^/_matrix/client/(api/v1|r0|v3)/rooms/[^/]+/initialSync$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/createRoom$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/publicRooms$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/joined_members$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/context/.*$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/members$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/state$"
    "^/_matrix/client/v1/rooms/.*/hierarchy$"
    "^/_matrix/client/(v1|unstable)/rooms/.*/relations/"
    "^/_matrix/client/v1/rooms/.*/threads$"
    "^/_matrix/client/unstable/im.nheko.summary/summary/.*$"
    "^/_matrix/client/v1/room_summary/.*$"
    "^/_matrix/client/(r0|v3|unstable)/account/3pid$"
    "^/_matrix/client/(r0|v3|unstable)/account/whoami$"
    "^/_matrix/client/(r0|v3|unstable)/account/deactivate$"
    "^/_matrix/client/(r0|v3)/delete_devices$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/devices(/|$)"
    "^/_matrix/client/versions$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/voip/turnServer$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/event/"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/joined_rooms$"
    "^/_matrix/client/v1/rooms/.*/timestamp_to_event$"
    "^/_matrix/client/(api/v1|r0|v3|unstable/.*)/rooms/.*/aliases"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/search$"
    "^/_matrix/client/(r0|v3|unstable)/user/.*/filter(/|$)"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/directory/room/.*$"
    "^/_matrix/client/(r0|v3|unstable)/capabilities$"
    "^/_matrix/client/(r0|v3|unstable)/notifications$"
    "^/_synapse/admin/v1/rooms/[^/]+$"
    "^/_matrix/client/(r0|v3|unstable)/keys/query$"
    "^/_matrix/client/(r0|v3|unstable)/keys/changes$"
    "^/_matrix/client/(r0|v3|unstable)/keys/claim$"
    "^/_matrix/client/(r0|v3|unstable)/room_keys/"
    "^/_matrix/client/(r0|v3|unstable)/keys/upload"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/keys/device_signing/upload$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/keys/signatures/upload$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/login$"
    "^/_matrix/client/(r0|v3|unstable)/register$"
    "^/_matrix/client/(r0|v3|unstable)/register/available$"
    "^/_matrix/client/v1/register/m.login.registration_token/validity$"
    "^/_matrix/client/(r0|v3|unstable)/password_policy$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/redact"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/send"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/state/"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/(join|invite|leave|ban|unban|kick)$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/join/"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/knock/"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/profile/"
    "^/_matrix/client/(r0|v3|unstable)/user_directory/search$"
    "^/_matrix/client/unstable/org.matrix.msc4140/delayed_events(/.*/restart)?$"
    "^/_matrix/client/(api/v1|r0|v3|unstable)/rooms/.*/messages$"
  ];

  # docs/workers.md @ synapse 1.159.0, "### `synapse.app.media_repository`".
  mediaRoutes = [
    "^/_matrix/media/"
    "^/_matrix/client/v1/media/"
    "^/_matrix/federation/v1/media/"
    "^/_synapse/admin/v1/purge_media_cache$"
    "^/_synapse/admin/v1/room/.*/media.*$"
    "^/_synapse/admin/v1/user/.*/media.*$"
    "^/_synapse/admin/v1/media/.*$"
    "^/_synapse/admin/v1/quarantine_media/.*$"
    "^/_synapse/admin/v1/users/.*/media$"
  ];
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
      ${hostName}.locations =
        let
          proxyTo = port: {
            proxyPass = "http://[::1]:${toString port}";
            extraConfig = ''
              proxy_set_header X-Forwarded-For $remote_addr;
              proxy_set_header X-Forwarded-Proto https;'';
          };
          # nginx evaluates regex locations in config order and takes the first match; the "/"
          # prefix location is only a fallback used when no regex matches, so its position in
          # the file never matters. The three pattern groups are mutually exclusive (verified
          # mechanically), so order among the regexes doesn't matter either. `priority = 100`
          # only groups the regexes ahead of "/" in the generated file for readability, not
          # for correctness.
          workerLocations =
            port: patterns:
            builtins.listToAttrs (
              map (
                pattern:
                lib.nameValuePair "~ ${pattern}" (
                  proxyTo port
                  // {
                    priority = 100;
                  }
                )
              ) patterns
            );
        in
        {
          "/" = proxyTo 8008;
        }
        // workerLocations workerPorts.federation federationRoutes
        // workerLocations workerPorts.client clientRoutes
        // workerLocations workerPorts.media mediaRoutes;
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
        enable_media_repo = false;
        media_instance_running_background_jobs = "media";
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
        federation = {
          worker_listeners = [
            (httpListener workerPorts.federation [ "federation" ])
            (metricsListener 9150)
          ];
          caches.global_factor = 0.5;
        };
        client = {
          worker_listeners = [
            (httpListener workerPorts.client [ "client" ])
            (metricsListener 9151)
          ];
          caches.global_factor = 0.5;
        };
        media = {
          worker_app = "synapse.app.media_repository";
          worker_listeners = [
            (httpListener workerPorts.media [ "media" ])
            (metricsListener 9152)
          ];
          caches.global_factor = 0.5;
        };
      };
    };
  };
}
