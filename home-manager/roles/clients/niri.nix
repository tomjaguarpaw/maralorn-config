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
      wf-recorder
      ;
    toggle-overlay = pkgs.writeShellScriptBin "toggle-overlay" ''
      if [[ "$(wlr-randr --json | jq 'map(select(.enabled)) | length')" == "2" ]]; then
        (makoctl mode -r show; eww close overlay-0 overlay-1; niri msg action close-overview) || (eww open-many overlay-0 overlay-1; niri msg action open-overview; makoctl mode -a show)
      else
        (makoctl mode -r show; niri msg action close-overview; eww close overlay-0) || (eww open overlay-0; makoctl mode -a show; niri msg action open-overview)
      fi
    '';

    run-or-raise = pkgs.writeShellScriptBin "run-or-raise" ''
      # Usage: run-or-raise <app_id> <command> [args...]
      # Example: run-or-raise firefox firefox
      # Example: run-or-raise org.gnome.Nautilus nautilus

      if [ $# -lt 2 ]; then
          echo "Usage: $0 <app_id> <command> [args...]"
          echo "Example: $0 firefox firefox"
          echo "Example: $0 org.gnome.Nautilus nautilus"
          exit 1
      fi

      APP_ID="$1"
      shift
      COMMAND="$@"

      # Query existing windows and get the ID of the first matching window
      WINDOW_ID=$(niri msg -j windows | jq -r ".[] | select(.app_id == \"$APP_ID\") | .id" | head -n1)

      if [ -n "$WINDOW_ID" ]; then
          # Focus existing window using its ID
          echo "Focusing existing window with ID: $WINDOW_ID"
          niri msg action focus-window --id "$WINDOW_ID"
      else
          # Spawn new instance
          echo "Spawning new instance: $COMMAND"
          niri msg action spawn -- $COMMAND
      fi
    '';
  };
}
