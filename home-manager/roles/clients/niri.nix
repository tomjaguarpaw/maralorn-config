{ pkgs, lib, ... }:
{
  xdg.configFile."niri/config.kdl".source = pkgs.runCommand "validated-niri-config" { } ''
    ln -s ${./niri-config.kdl} $out
    ${lib.getExe pkgs.niri} validate -c $out
  '';
}
