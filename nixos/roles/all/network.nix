{ config, lib, ... }:
let
  inherit (config.myOptions) hosts;
  inherit (config.networking) hostName;
in
{
  networking = {
    resolvconf.dnsExtensionMechanism = false; # this breaks dnssec but is necessary for certain bad-behaved hotspots
    firewall = {
      enable = true; # It’s the default, but better make sure.
      allowPing = true;
    };
    nftables.enable = true; # Uses firewall variables since 23.05
    useNetworkd = true;
    useDHCP = false; # enabled per interface
    hosts =
      let
        replaceLocalHost =
          host: ips:
          if host == hostName then
            {
              AAAA = "::1";
              A = "127.0.0.1";
            }
          else
            ips;
      in
      lib.zipAttrs (
        lib.mapAttrsToList (host: ips: {
          ${(replaceLocalHost host ips).AAAA or null} = "${host}.maralorn.de";
          ${(replaceLocalHost host ips).A or null} = "${host}.maralorn.de";
        }) config.myOptions.hosts
        ++ lib.mapAttrsToList (
          host:
          { address, ... }:
          let
            mkHost = name: "${name} ${name}.maralorn.de";
            name = "${host} ${host}.vpn.maralorn.de ${
              lib.concatMapStringsSep " " mkHost config.myOptions.hosts.aliases.${host} or [ ]
            }";
          in
          {
            ${(replaceLocalHost host { A = address; }).A} = name;
          }
        ) config.myOptions.meshHosts
      );
  };
  systemd.network.wait-online.anyInterface = true;
  myOptions.virtualHosts = lib.genAttrs (hosts.aliases.${hostName} or [ ]) (
    name: "${name}.maralorn.de"
  );
}
