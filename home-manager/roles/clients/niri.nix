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
      # The overlay and niri's overview are torn down together: a press closes whatever is up,
      # and only opens when both are down.
      if ! active_windows=$(eww active-windows); then
        echo "toggle-overlay: cannot reach the eww daemon, doing nothing" >&2
        exit 1
      fi
      mapfile -t open_overlays < <(grep '^overlay-' <<<"$active_windows" | cut -d: -f1)

      # Refuse rather than read a malformed answer as a direction.
      overview_open=$(niri msg -j overview-state | jq -r '.is_open')
      if [[ "$overview_open" != "true" && "$overview_open" != "false" ]]; then
        echo "toggle-overlay: unexpected overview-state '$overview_open', doing nothing" >&2
        exit 1
      fi

      if [[ "''${#open_overlays[@]}" -gt 0 || "$overview_open" == "true" ]]; then
        eww close "''${open_overlays[@]}"
        niri msg action close-overview
        makoctl mode -r show
      else
        # eww.yuck pins overlay-N to monitor N, so overlay-1 only exists with a second output.
        if [[ "$(wlr-randr --json | jq 'map(select(.enabled)) | length')" == "2" ]]; then
          eww open-many overlay-0 overlay-1
        else
          eww open overlay-0
        fi
        niri msg action open-overview
        makoctl mode -a show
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
          niri msg action focus-window --id "$WINDOW_ID"
      else
          niri msg action spawn -- $COMMAND
      fi
    '';
  };
}
