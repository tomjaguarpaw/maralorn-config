{ pkgs, lib, ... }:
let
  package = pkgs.haskellPackages.arbtt;
in
{
  home.packages = [ package ];
  home.file.".arbtt/categorize.cfg".text = ''
    $idle > 60 ==> tag inactive,
    tag Program:$current.program,
    tag Title:$current.title,
    current window $title =~ m!/git/([^/]*)! ==> tag Project:$1,
    current window $program == ["Signal","Element","Discord","org.telegram.desktop"] ==> tag Graph:chat,
    current window $title =~ /asecamp/ ==> tag Graph:basecamp,
    current window $title =~ [/eomutt/,/todo\.darmstadt/,/notes\.maralorn.de/] ==> tag Graph:orga,
    current window $title =~ [/connect/,/heilmann/] ==> tag Graph:heilmann,
    current window $title =~ [/nixos/,/nixpkgs/] ==> tag Graph:nix,
    current window $title =~ [/reflex/,/obsidiansystems/] ==> tag Graph:reflex,
    current window $title =~ [/haskell/,/ghc-proposals/] ==> tag Graph:haskell,
    current window $title =~ m!git/config! ==> tag Graph:config,
    current window $title =~ [/github/,/git/,/jj/,/tig/] ==> tag Graph:dev,
    current window $program == "mpv" ==> tag Graph:video,
    current window $title =~ m!youtube! ==> tag Graph:video,
    current window $title =~ m!watchfeeds! ==> tag Graph:video,
    current window $program == "Chromium" ==> tag Graph:chromium,
    current window $program == "kitty" ==> tag Graph:term,
    current window $program == "firefox" ==> tag Graph:browser,
    $idle < 60 ==> tag Graph:other
  '';
  systemd.user = {
    timers = {
      my-arbtt-capture = {
        Timer.OnCalendar = "*:*:10/20";
        Install.WantedBy = [ "timers.target" ];
      };
      arbtt-refresh-graph = {
        Timer.OnCalendar = "*:00/15";
        Install.WantedBy = [ "timers.target" ];
      };
      arbtt-prune = {
        Timer = {
          OnCalendar = "monthly";
          Persistent = true;
        };
        Install.WantedBy = [ "timers.target" ];
      };
    };
    services = {

      arbtt-refresh-graph.Service = {
        Environment = "PATH=${
          lib.makeBinPath [
            pkgs.python3
            package
          ]
        }";
        ExecStart = pkgs.writeShellScript "refresh-arbtt-graph" ''
          cd ~/git/arbtt-graph
          ./update
        '';
        Type = "oneshot";
      };

      arbtt-prune.Service = {
        Type = "oneshot";
        Environment = "PATH=${
          lib.makeBinPath [
            package
            pkgs.jq
            pkgs.coreutils
          ]
        }";
        ExecStart = pkgs.writeShellScript "arbtt-prune" ''
          set -euo pipefail
          log="$HOME/.arbtt/capture.log"
          tmp="$log.tmp"
          [ -e "$log" ] || exit 0
          cutoff=$(date -u -d '90 days ago' +%FT%TZ)
          rm -f "$tmp"
          arbtt-dump -f "$log" -t JSON \
            | jq -c --arg cutoff "$cutoff" 'map(select(.date >= $cutoff))' \
            | arbtt-import -t JSON -f "$tmp"
          mv -f "$tmp" "$log"
        '';
      };

      arbtt-graph = {
        Service = {
          Environment = "PATH=${lib.makeBinPath [ package ]}";
          ExecStart = pkgs.writeShellScript "serve-arbtt-graph" ''
            cd ~/git/arbtt-graph/render
            ${lib.getExe pkgs.simple-http-server} -i -p 9999
          '';
        };
        Install.WantedBy = [ "default.target" ];
      };

      my-arbtt-capture.Service = {
        ExecStart =
          pkgs.writers.writeHaskell "my-arbtt-capture"
            { libraries = builtins.attrValues pkgs.myHaskellScriptPackages; }
            (
              builtins.replaceStrings
                [
                  "\"niri\" -- NIX_BIN"
                  "\"jq\" -- NIX_BIN"
                  "\"arbtt-import\" -- NIX_BIN"
                ]
                [
                  "\"${lib.getExe pkgs.niri}\""
                  "\"${lib.getExe pkgs.jq}\""
                  "\"${lib.getExe' package "arbtt-import"}\""
                ]
                (builtins.readFile ./my-arbtt-capture.hs)
            );
        Type = "oneshot";
      };
    };

  };
}
