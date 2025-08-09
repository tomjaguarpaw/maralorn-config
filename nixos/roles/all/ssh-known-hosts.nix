{ lib, config, ... }:
{
  programs.ssh.knownHosts = lib.mapAttrs (_: aliases: {
    extraHostNames = map (alias: "${alias}.maralorn.de") aliases;
  }) config.myOptions.global.aliases;
}
