{
  pkgs,
  lib,
  config,
  mylib,
  ...
}:
let
  restartSec = 10;
  status-listen = pkgs.writeShellScriptBin "status-listen" ''
    while true; do socat -u "UNIX-CONNECT:/run/user/1000/status/$1" -; sleep 1s; done
  '';
  open-bars = pkgs.writeShellScript "open-bars" ''
    open-bars () {
      if [[ "$(wlr-randr --json | jq 'map(select(.enabled)) | length')" == "2" ]]; then
        eww open-many topbar-0 topbar-1
      else
        eww open topbar-0
      fi
    }

    open-bars
  '';
in
{

  systemd.user.services.eww = {
    Unit = {
      Description = "EWW";
      Wants = [ "status-script.service" ];
      After = [
        "status-script.service"
        "graphical-session.target"
      ];
      PartOf = [ "graphical-session.target" ];
      Requires = [ "graphical-session.target" ];
      StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
    Install.WantedBy = [ "niri.service" ];
    Service = {
      Environment = "PATH=${
        lib.makeBinPath [
          pkgs.coreutils
          pkgs.jq
          pkgs.socat
          pkgs.bash
          pkgs.curl
          pkgs.gitMinimal
          pkgs.lix
          pkgs.jaq
          pkgs.wlr-randr
          pkgs.ripgrep
          status-listen
          config.programs.eww.package
          config.programs.rbw.package
        ]
      }";
      ExecStart = pkgs.writeShellScript "run-eww-with-bars" ''
        ${open-bars} &
        ${lib.getExe config.programs.eww.package} daemon --no-daemonize --restart
      '';
      ExecStartPost = [ ];
      Restart = "always";
      RestartSec = restartSec;
    };
  };

  programs.eww = {
    enable = true;
    yuckConfig = builtins.readFile ./eww-config/eww.yuck;
    scssConfig = builtins.readFile ./eww-config/eww.scss;
  };
}
