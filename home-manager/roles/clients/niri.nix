{ pkgs, lib, ... }:
{
  xdg.configFile."niri/config.kdl".source = pkgs.runCommand "validated-niri-config" { } ''
    ln -s ${./niri-config.kdl} $out
    ${lib.getExe pkgs.niri} validate -c $out
  '';
  home.packages = builtins.attrValues {
    inherit (pkgs)
      xwayland-satellite
      swaybg
      wlr-randr
      wlrctl
      wlr-layout-ui
      wlr-which-key
      ;
    toggle-overlay = pkgs.writeShellScriptBin "toggle-overlay" ''
      if [[ "$(wlr-randr --json | jq 'map(select(.enabled)) | length')" == "2" ]]; then
        (makoctl mode -r show; eww close overlay-0 overlay-1; niri msg action close-overview) || (eww open-many overlay-0 overlay-1; niri msg action open-overview; makoctl mode -a show)
      else
        (makoctl mode -r show; niri msg action close-overview; eww close overlay-0) || (eww open overlay-0; makoctl mode -a show; niri msg action open-overview)
      fi
    '';
  };
}
