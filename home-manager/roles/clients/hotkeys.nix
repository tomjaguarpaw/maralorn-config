{
  pkgs,
  config,
  lib,
  ...
}:
let
  link = url: "firefox ${url}";
  term = cmd: "${config.home.sessionVariables.TERMINAL} ${cmd}";
  edit_dir = dir: term (shell "cd ${dir}; hx ${dir}");
  shell = cmd: "sh -c '${cmd}'";
  with-mic-check = cmd: shell "${config.home.sessionVariables.TERMINAL} mic-check; ${cmd}";
  submenu = desc: submenu: {
    inherit desc submenu;
  };
  cmd = desc: cmd: {
    inherit desc cmd;
  };
  hotkeys = {
    font = "B612 Mono 16";
    color = "#4c4f69";
    background = "#eff1f5";
    border = "#1e66f5";
    border_width = 2;
    corner_r = 0;
    padding = 10;
    separator = "  ";
    menu = {
      m = submenu "Mode" (
        let
          mode = mode: cmd mode (shell "echo ${mode} > ~/.mode");
        in
        {
          d = mode "DND";
          n = mode "Normal";
          s = mode "Sort";
        }
      );

      o = submenu "Orga" {
        t = cmd "Tasks" (link "https://todo.darmstadt.ccc.de/projects/33/kanban");
        c = cmd "Checklisten" (link "https://todo.darmstadt.ccc.de/projects/-4/list");
        k = cmd "Kalendar" (term "ikhal");
        n = cmd "Notes" (link "https://notes.maralorn.de/doc/scratchpad-VEtvbVwIAT");
      };

      h = submenu "Heilmann" {
        k = cmd "Klog" (shell "EDITOR='hx' kitty klog edit");
        c = cmd "Chat" (link "https://3.basecamp.com/3601168/projects");
        i = cmd "Issueboard" (
          link "https://github.com/orgs/heilmannsoftware/projects/17/views/5?groupedBy%5BcolumnId%5D=126215311\\&filterQuery=assignee%3A%40me+-status%3ADone"
        );
        t = cmd "Top100" (
          link "https://github.com/orgs/heilmannsoftware/projects/17/views/38?sliceBy%5Bvalue%5D=maralorn"
        );
        a = cmd "Actions" (
          link "https://github.com/heilmannsoftware/connect/actions?query=actor%3Amaralorn"
        );
        p = cmd "Pull Requests" (
          link "https://github.com/pulls?q=is%3Aopen+is%3Apr+author%3Amaralorn+archived%3Afalse+user%3Aheilmannsoftware"
        );
        r = cmd "Review Requests" (
          link "https://github.com/pulls?q=is%3Aopen+is%3Apr+org%3Aheilmannsoftware+review-requested%3A%40me"
        );
      };

      p = submenu "Power" {
        s = cmd "Shutdown" "systemctl poweroff";
        u = cmd "Suspend" "systemctl suspend";
        r = cmd "Reboot" "systemctl reboot";
        o = cmd "Logout" "niri msg action quit";
        l = cmd "Lock" "swaylock";
        i = submenu "Idle-Daemon" {
          d = cmd "Disable" "systemctl --user stop swayidle";
          e = cmd "Enable" "systemctl --user start swayidle";
        };
      };

      s = submenu "SSH" (
        let
          ssh = host: term "kitten ssh ${host}";
        in
        {
          h = cmd "hera via vpn" (ssh "hera.vpn.maralorn.de");
          a = cmd "athene via vpn" (ssh "athene.vpn.maralorn.de");
          z = cmd "zeus via vpn" (ssh "zeus.vpn.maralorn.de");
          r = cmd "remote-builder" (ssh "phoibe.cased.de");
          b = cmd "backup-server" (ssh "borg.cased.de");
          e = cmd "shells" (ssh "shells");
          v = cmd "bach (ved)" (ssh "bach.vocalensemble-darmstadt.de");
          n = cmd "nixbuild.net" "${pkgs.rlwrap}/bin/rlwrap ssh eu.nixbuild.net shell";
          l = cmd "athene via local network" (ssh "athene.fritz.box");
          p = cmd "hera via public v4" (ssh "hera-v4");
          s = submenu "Heilmann Software" {
            c = cmd "console" (ssh "console.heilmannsoftware.net");
            i = cmd "ci-builder" (ssh "nixcache.heilmannsoftware.net");
            b = cmd "beta-server" (ssh "beta.connect.production.heilmannsoftware.net");
            p = cmd "production-server" (ssh "app.connect.production.heilmannsoftware.net");
            t = cmd "test-server" (ssh "app.connect.staging.heilmannsoftware.net");
            d = cmd "demo-server" (ssh "demo.connect.staging.heilmannsoftware.net");
          };
        }
      );

      u = submenu "Sound" {
        p = cmd "Play/Pause" "${pkgs.playerctl}/bin/playerctl play-pause";
        o = cmd "Toggle Output Mute" "${pkgs.pulseaudio}/bin/pactl set-sink-mute @DEFAULT_SINK@ toggle";
        i = cmd "Toggle Input Mute" "${pkgs.pulseaudio}/bin/pactl set-source-mute @DEFAULT_SOURCE@ toggle";
        m =
          let
            mpdclient = host: shell "switch-mpd ${host}; kitty ncmpcpp -h ${host}";
          in
          submenu "MPD" {
            l = cmd "Lokal" (mpdclient "::");
            a = cmd "Athene" (mpdclient "athene");
            o = cmd "Lounge" (mpdclient "lounge.cccda.de");
            k = cmd "Kitchen" (mpdclient "kitchen.cccda.de");
            s = cmd "Space" (mpdclient "burbon.cccda.de");
          };
        f = submenu "Forward to Athene" {
          c = cmd "Connect" "pactl load-module module-tunnel-sink server=athene";
          d = cmd "Disconnect" "pactl unload-module module-tunnel-sink";
        };
        l = cmd "Lautstärke" "pavucontrol";
        h = submenu "Headset" {
          e = submenu "Earplugs" {
            c = cmd "connect" "bluetoothctl connect 00:00:AB:BD:7D:68";
            d = cmd "disconnect" "bluetoothctl disconnect 00:00:AB:BD:7D:68";
          };
          o = submenu "Overears" {
            c = cmd "connect" "bluetoothctl connect E8:EE:CC:25:66:C3";
            d = cmd "disconnect" "bluetoothctl disconnect E8:EE:CC:25:66:C3";
          };
        };
      };

      a = submenu "Apps" {
        c = cmd "Config" (edit_dir "~/git/config");
        f = cmd "Files" "nautilus";
        g = submenu "Games" {
          h = cmd "Heroic Launcher" "heroic";
          s = cmd "Steam Lanucher" "steam";
          w = cmd "The Witcher 3" "xdg-open heroic://launch/gog/1495134320";
          b = cmd "Baldurs Gate 3" "steam steam://rungameid/1086940";
          g = cmd "Guild Wars 2" "xdg-open heroic://launch/sideload/9gC1jhFqE9cV2xNz43ciaE";
          m = cmd "Minecraft" "prismlauncher";
          f = cmd "Factorio" "factorio";
        };
      };

      w = submenu "Web" (
        let
          webCmd = prompt: prepend: cmd prompt "web-launcher '${prompt}' '${prepend}'";
        in
        {
          b = webCmd "Web" "";
          p = cmd "Private Browser" "firefox --private-window";
          c = cmd "Chromium" "chromium";
          v = cmd "Watchfeeds" (term "watchfeeds");
          o = webCmd "Open (Feeling Lucky)" "!";
          q = webCmd "Quick assistant" "!q";
          t = webCmd "Thorough assistant" "!th";
          y = webCmd "YouTube" "!yt";
          i = webCmd "GitHub" "!gh";
          w = webCmd "Wikipedia" "!wen";
          d = webCmd "German Wikipedia" "!wde";
          m = webCmd "Maps" "!m";
          x = webCmd "Man Pages" "!man";
          e = webCmd "News" "!n";
          l = webCmd "Translate" "!dpl";
          g = webCmd "Geizhals" "!ghde";

          n = submenu "Nix" {
            p = webCmd "NixOS Packages" "!nixpkgs";
            o = webCmd "NixOS Options" "!nixopt";
            m = webCmd "Nix manual" "!nixman";
            n = webCmd "Noogle" "!noogle";
            r = webCmd "nixpkgs repo" "!nr";
          };

          h = submenu "Haskell" {
            k = webCmd "Hackage" "!hkg";
            h = webCmd "Hoogle" "!h";
            l = webCmd "Local Hoogle" "!hl";
            s = webCmd "Heilmann Software Hoogle" "!hs";
          };
        }
      );

      e = submenu "Passmenu" (
        let
          copy-password = cmd: shell "${cmd} | wl-copy";
        in
        {
          u = cmd "Unlock" (copy-password "rbw get bitwarden");
          p = cmd "Password" (term (copy-password "rbw-fzf"));
          o = cmd "OTP" (term (copy-password "rbw-totp-fzf"));
        }
      );

      c = submenu "Communication" {
        m = cmd "Matrix" "element-desktop";
        a = cmd "Mail" (term "mail");
        u = submenu "Mumble" {
          c = cmd "CDA" (with-mic-check "mumble mumble://maralorn@mumble.hax404.de");
          n = cmd "Nixos" (with-mic-check "mumble mumble://maralorn@lassul.us/nixos");
          d = cmd "CCC" (with-mic-check "mumble mumble://maralorn@mumble.c3pb.de");
        };
        w = cmd "Weechat" (term "weechat");
        s = cmd "Signal" "signal-desktop";
        z = cmd "Zoom" (with-mic-check "zoom");
        t = cmd "Telegram" "telegram-desktop";
        r = cmd "Rocket" "rocketchat-desktop";
        d = cmd "Discord" (with-mic-check "Discord");
        x = cmd "Tmate" (term "tmate");
      };

      n = cmd "Monitor" (term "htop");

      "1" = submenu "W17" {
        s = cmd "Strichliste" (link "https://strichliste.cccda.de/#!/user/56");
        h = cmd "Hub" (link "https://hub.cccda.de");
        u = cmd "Summer" (term "ssh door@burbon.cccda.de buzzer");
        o = cmd "Open" (term "ssh door@burbon.cccda.de open");
        c = cmd "Close" (term "ssh door@burbon.cccda.de close");
      };

      d = cmd "Dismiss last notification" "makoctl dismiss";

      t = submenu "Timers" {
        s = cmd "Start Pomodoro" (shell "set-timer Pause; set-timer Pomodoro 25minutes");
        p = cmd "Pause Pomodoro" (shell "set-timer Pomodoro; set-timer Pause 5minutes");
        x = cmd "Stop Pomodoro" (shell "set-timer Pause; set-timer Pomodoro");
        e = cmd "Start Tee" "set-timer Tee 7minutes";
        t = cmd "Stop Tee" "set-timer Tee";
        c = cmd "Clear Timers" (shell "echo [] > ~/.timers");
      };

      i = cmd "Emoji" (lib.getExe pkgs.emote);

      l = cmd "Launch" "fuzzel --prompt='cmd ' --list-executables-in-path";
    };
  };

  my-hotkeys = pkgs.writeShellScriptBin "my-hotkeys" "${lib.getExe pkgs.wlr-which-key} ${pkgs.writeText "hotkeys.yaml" (builtins.toJSON hotkeys)}";

  web-launcher = pkgs.writeShellScriptBin "web-launcher" ''
    prompt="$1"
    prepend="$2"
    input="$(fuzzel -l0 --dmenu --prompt="$prompt ")" || exit $?
    query="$prepend''${prepend:+''${input:+ }}$input"
    if [ -z "$query" ]; then
        firefox
    elif [[ "$query" =~ ^https?:// ]] || [[ "$query" =~ ^[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}(/.*)?$ ]]; then
        firefox --new-tab "$query"
    else
        firefox --new-tab "https://kagi.com/search?q=$query"
    fi
  '';
in
{
  home.packages = [
    my-hotkeys
    web-launcher
  ];
}
