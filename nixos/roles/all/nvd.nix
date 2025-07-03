{ pkgs, lib, ... }:
{
  system.activationScripts.diff = {
    supportsDryActivation = true;
    text = ''
      ${lib.getExe pkgs.nvd} --nix-bin-dir=${lib.getBin pkgs.lix}/bin diff /run/current-system "$systemConfig"
    '';
  };
}
