{
  config,
  lib,
  mylib,
  ...
}:
let
  inherit (config.networking) hostName;
  inherit (config.myOptions.global) publicAliases vpnPeers;
in
{
  services = {
    prometheus.exporters.nginx = {
      inherit (config.services.nginx) enable;
    };

    nginx = {
      enable = lib.mkDefault (config.myOptions.local.virtualHosts != { });
      virtualHosts = lib.mapAttrs' (name: hostname: {
        name = hostname;
        value = {
          forceSSL = true;
          enableACME = true;
          extraConfig = lib.optionalString (!(builtins.elem name (publicAliases.${hostName} or [ ]))) ''
            satisfy any;
            ${lib.concatMapStringsSep "\n" (ip_range: "allow ${ip_range};") [
              "127.0.0.1/30"
              "::1/128"
              "${vpnPeers.hera.address}/24"
              "${vpnPeers.hera.address6}/112"
            ]}
            deny all;
          '';
        };
      }) config.myOptions.local.virtualHosts;
      statusPage = true;
      recommendedOptimisation = true;
      recommendedGzipSettings = true;
      recommendedTlsSettings = true;
      clientMaxBodySize = "500m";
    };
  };

  systemd.services =
    let
      hosts = builtins.attrNames config.services.nginx.virtualHosts;
      makeConfig =
        host:
        let
          restartSec = 120;
          burst = 3;
        in
        {
          name = "acme-${host}";
          value = {
            # Let's Encrypt Failed Validation Limit allows 5 retries per hour, per account, hostname and hour.
            serviceConfig = {
              Restart = "on-failure";
              RestartSec = lib.mkForce restartSec; # Upstream sets 900s but does not change StartLimit
            };
            unitConfig = {
              StartLimitIntervalSec = lib.mkForce (mylib.startLimitIntervalSec { inherit restartSec burst; });
              StartLimitBurst = burst;
            };
          };
        };
    in
    {
      prometheus-nginx-exporter =
        let
          restartSec = 10;
        in
        {
          serviceConfig.RestartSec = restartSec;
          unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
        };
    }
    // builtins.listToAttrs (map makeConfig hosts);
}
