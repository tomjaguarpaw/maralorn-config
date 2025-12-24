let
  makeProbe = module: targets: {
    job_name = "blackbox ${module}";
    metrics_path = "/probe";
    params.module = [ module ];
    static_configs = [
      {
        inherit targets;
        labels.alert_type = "infrastructure";
      }
    ];
    relabel_configs = [
      {
        source_labels = [
          "job"
          "__address__"
        ];
        target_label = "name";
        separator = " against ";
      }
      {
        source_labels = [ "__address__" ];
        target_label = "__param_target";
      }
      {
        source_labels = [ "__param_target" ];
        target_label = "instance";
      }
      {
        # The blackbox exporter's real hostname:port.
        target_label = "__address__";
        replacement = "localhost:9115";
      }
    ];
  };
in
{ config, lib, ... }:
{
  # Ensure blackbox exporter waits for network and DNS
  systemd.services.prometheus-blackbox-exporter = {
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
  };

  services.prometheus = {
    exporters.blackbox = {
      enable = true;
      configFile = ./blackbox_rules.yml;
      extraFlags = [ "--log.prober=info" ];
    };
    scrapeConfigs = [
      (makeProbe "icmp4" [
        "hera.maralorn.de"
        "bach.vocalensemble-darmstadt.de"
        "athene.maralorn.de"
      ])
      (makeProbe "icmp6" [
        "hera.maralorn.de"
        "bach.vocalensemble-darmstadt.de"
        "athene.maralorn.de"
      ])
      (makeProbe "tls_connect" [
        "hera.maralorn.de:993"
        "hera.maralorn.de:465"
        "bach.vocalensemble-darmstadt.de:993"
      ])
      (makeProbe "smtp_starttls" [
        "bach.vocalensemble-darmstadt.de:587"
        "hera.maralorn.de:25"
      ])
      (makeProbe "http" (
        [ "hera.maralorn.de" ]
        ++ lib.pipe (config.myOptions.global.aliases.athene ++ config.myOptions.global.aliases.hera) [
          (builtins.filter (name: name != "cache"))
          (map (name: "http://${name}.maralorn.de/"))
        ]
      ))
      (makeProbe "https" (
        [
          "https://hera.maralorn.de"

          "https://lists.vocalensemble-darmstadt.de"
          "https://www.vocalensemble-darmstadt.de"
        ]
        ++ lib.pipe (config.myOptions.global.aliases.athene ++ config.myOptions.global.aliases.hera) [
          (builtins.filter (name: name != "cache"))
          (map (name: "https://${name}.maralorn.de/"))
        ]
      ))
    ];
  };
}
