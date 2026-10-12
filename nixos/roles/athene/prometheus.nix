{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.myOptions.local) virtualHosts;
  hostJobs = name: flaky: [
    {
      inherit name;
      host = "${name}:9100";
      inherit flaky;
    }
    {
      name = "${name} versions";
      host = "${name}:9077";
      inherit flaky;
    }
    {
      name = "${name} user services";
      host = "${name}:9558";
      inherit flaky;
    }
    {
      name = "nginx on ${name}";
      host = "${name}:9113";
      inherit flaky;
    }
  ];

  targets =
    hostJobs "athene" false
    ++ [
      {
        name = "home assistant on athene";
        metrics_path = "/api/prometheus";
        host = "[::1]:8123";
      }
    ]
    ++ hostJobs "hera" false
    ++ [
      {
        name = "postfix on hera";
        host = "hera:9154";
      }
      {
        name = "matrix-synapse on hera";
        metrics_path = "/_synapse/metrics";
        host = "hera:9148";
      }
      {
        name = "forgejo on hera";
        metrics_path = "/metrics";
        host = "code.maralorn.de";
      }
    ]
    ++
      map
        (worker: {
          name = "matrix-synapse ${worker.name} on hera";
          metrics_path = "/_synapse/metrics";
          host = "hera:${toString worker.port}";
        })
        [
          {
            name = "federation-sender";
            port = 9149;
          }
          {
            name = "federation";
            port = 9150;
          }
          {
            name = "client";
            port = 9151;
          }
          {
            name = "media";
            port = 9152;
          }
        ]
    ++ hostJobs "hephaistos" true
    ++ hostJobs "zeus" true
    ++ [
      # Vocalensemble
      {
        name = "bach.ved";
        host = "bach.vocalensemble-darmstadt.de:9100";
      }
      {
        name = "postfix on bach.ved";
        host = "bach.vocalensemble-darmstadt.de:9154";
      }
    ];
in
{
  environment.persistence.snapshoted.directories = [ "/var/lib/prometheus2" ];
  services = {
    nginx.virtualHosts.${virtualHosts.monitoring}.locations."/".proxyPass =
      "http://localhost:${toString config.services.prometheus.port}";
    prometheus = {
      enable = true;
      port = 9089;
      extraFlags = [
        "--query.lookback-delta=180m"
        "--storage.tsdb.retention.time=180d"
      ];
      webExternalUrl = "https://${virtualHosts.monitoring}";
      ruleFiles =
        let
          fine_sensors = [
            {
              metric = "hass_sensor_temperature_celsius";
              entity = "sensor.670dcb_bme280_temperature";
            }
            {
              metric = "hass_sensor_temperature_celsius";
              entity = "sensor.670dbe_bme280_temperature";
            }
            {
              metric = "hass_sensor_humidity_percent";
              entity = "sensor.670dcb_bme280_humidity";
            }
            {
              metric = "hass_sensor_humidity_percent";
              entity = "sensor.670dbe_bme280_humidity";
            }
            {
              metric = "hass_sensor_humidity_percent";
              entity = "sensor.wall_humidity_schlafzimmer";
            }
            {
              metric = "hass_sensor_temperature_celsius ";
              entity = "sensor.smoothed_outside_temperature";
            }
          ];
          entities = [
            "climate.kueche"
            "climate.schlafzimmer"
            "climate.wohnzimmer"
            "binary_sensor.schlafzimmerfenster"
          ]
          ++ builtins.map (x: "switch.${x}") [
            "lichterkette_kartenwand"
            "lueftung_bad"
            "luftentfeuchter"
            "lichterkette_schrank"
            "stern"
          ]
          ++ builtins.map (x: x.entity) fine_sensors;
          rules =
            (builtins.map (entity: {
              alert = builtins.replaceStrings [ "." ] [ "_" ] "hass_${entity}_unavailable";
              expr = "hass_entity_available{entity=\"${entity}\"} == 0";
              for = if entity == "binary_sensor.schlafzimmerfenster" then "48h" else "1h";
              labels.severity = "critical";
              annotations.description = "{{ $labels.friendly_name }} is unavailable.";
            }) entities)
            ++ builtins.map (sensor: {
              alert = builtins.replaceStrings [ "." ] [ "_" ] "hass_${sensor.entity}_stale";
              expr = "changes(${sensor.metric}{entity=\"${sensor.entity}\"}[12h]) == 0";
              for = "5m";
              labels.severity = "critical";
              annotations.description = "{{ $labels.friendly_name }} is not updating.";
            }) fine_sensors;
          alerts.groups = [
            {
              name = "nix-source-rules";
              inherit rules;
            }
          ];
        in
        [
          ./rules.yml
          ((pkgs.formats.yaml { }).generate "nix-sourced-rules.yaml" alerts)
        ];
      scrapeConfigs =
        let
          alert_type = "infrastructure";
        in
        map (
          entry:
          let
            inherit (entry) name;
          in
          {
            job_name = name;
            metrics_path = entry.metrics_path or null;
            static_configs = [
              {
                targets = [ entry.host ];
                labels = {
                  inherit name;
                  inherit alert_type;
                  flaky = lib.boolToString entry.flaky or false;
                };
              }
            ];
          }
        ) targets;
    };
  };
}
