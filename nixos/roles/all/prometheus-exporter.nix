{ pkgs, config, ... }:
let
  textfilesDir = "/var/cache/prometheus-textfiles"; # see folder-size-exporter.nix
in
{
  services.prometheus.exporters.node = {
    enable = true;
    enabledCollectors = [
      "systemd"
      "logind"
    ];
    disabledCollectors = [ "timex" ];
    extraFlags = [
      "--collector.textfile.directory ${textfilesDir}"
    ];
  };

  systemd.services.version-exporter = {
    description = "Write version for promtext exporter";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    path = [
      pkgs.lix
      pkgs.git
    ];
    wantedBy = [ "multi-user.target" ];
    script = ''
      mkdir -p ${textfilesDir}
      ${
        pkgs.writers.writeHaskell "version-metrics"
          {
            libraries = builtins.attrValues pkgs.myHaskellScriptPackages;
          }
          (
            builtins.replaceStrings [ "OS_RELEASE" ] [ config.system.nixos.version ] (
              builtins.readFile ./metrics.hs
            )
          )
      } ${textfilesDir}/version.prom'';
  };
}
