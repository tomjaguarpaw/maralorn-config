{ pkgs, lib, ... }:
{
  system.activationScripts.diff = {
    supportsDryActivation = true;
    text = ''
      ${lib.getExe pkgs.dix} /run/current-system "$systemConfig" || true
    '';
  };
}
