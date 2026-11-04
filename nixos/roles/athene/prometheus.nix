{
  config,
  lib,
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
      ruleFiles = [ ./rules.yml ];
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
