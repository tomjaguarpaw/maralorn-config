{
  config,
  lib,
  pkgs,
  ...
}:
{
  services.ddclient = {
    enable = true;

    # INWX configuration
    protocol = "inwx";
    username = "athene.maralorn.de";
    passwordFile = config.age.secrets."inwx-dyndns-pw".path;
    domains = [ "athene.maralorn.de" ];

    # IPv4 configuration - hardcoded to hera's address
    usev4 = "ipv4, ipv4=${config.myOptions.global.publicHosts.hera.A}";

    # IPv6 configuration - get from enp1s0 interface
    usev6 = "ifv6, ifv6=enp1s0";

    # Additional settings
    ssl = true;
    verbose = true;
  };
  systemd.services.ddclient.environment.PATH = lib.mkForce (
    lib.makeBinPath [
      pkgs.coreutils
      pkgs.iproute2
    ]
  );

}
