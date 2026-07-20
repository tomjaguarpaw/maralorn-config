{
  pkgs,
  lib,
  ...
}:
let
  wait-for-tray = pkgs.writeShellScript "wait-for-sni-watcher" ''
    for _ in $(seq 1 15); do
      if ${lib.getExe' pkgs.systemd "busctl"} --user --quiet call org.freedesktop.DBus /org/freedesktop/DBus \
          org.freedesktop.DBus GetNameOwner s org.kde.StatusNotifierWatcher >/dev/null 2>&1; then
        exit 0
      fi
      ${lib.getExe' pkgs.coreutils "sleep"} 3
    done
    echo "wait-for-sni-watcher: no StatusNotifierWatcher after 45s, starting anyway" >&2
  '';
  messengers = [
    {
      pkg = pkgs.signal-desktop;
      args = [ "--start-in-tray" ];
    }
    {
      pkg = pkgs.element-desktop;
      args = [ "--hidden" ];
    }
    {
      pkg = pkgs.telegram-desktop;
      args = [ "-startintray" ];
    }
  ];
  mkService =
    { pkg, args }:
    {
      name = pkg.meta.mainProgram;
      value = {
        Unit = {
          Description = "${pkg.meta.mainProgram} messenger";
          After = [
            "graphical-session.target"
            "eww.service"
          ];
          PartOf = [ "graphical-session.target" ];
          Requires = [ "graphical-session.target" ];
        };
        Install.WantedBy = [ "niri.service" ];
        Service = {
          ExecStartPre = wait-for-tray;
          ExecStart = lib.concatStringsSep " " ([ (lib.getExe pkg) ] ++ args);
        };
      };
    };
in
{
  systemd.user.services = builtins.listToAttrs (map mkService messengers);
}
