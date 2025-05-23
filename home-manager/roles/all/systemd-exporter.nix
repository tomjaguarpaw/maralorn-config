{ pkgs, lib, ... }:
{
  systemd.user.services.prometheus-systemd-exporter = {
    Unit.Description = "Prometheus systemd exporter";
    Service.ExecStart = "${lib.getExe pkgs.prometheus-systemd-exporter} --systemd.collector.user";
    Install.WantedBy = [ "default.target" ];
  };
}
