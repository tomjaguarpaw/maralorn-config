{
  pkgs,
  config,
  lib,
  ...
}:
let
  link = url: "firefox ${url}";
  term = app_id: cmd: "${config.home.sessionVariables.TERMINAL} --app-id ${app_id} ${cmd}";
  edit_dir = dir: term "yazi" (shell "cd ${dir}; yazi ${dir}");
  shell = cmd: "sh -c '${cmd}'";
  with-mic-check = cmd: shell "${config.home.sessionVariables.TERMINAL} mic-check; ${cmd}";
  submenu = desc: submenu: {
    inherit desc submenu;
  };
  run-or-raise = app_id: cmd: "run-or-raise ${app_id} ${cmd}";
  run-or-raise-term = app_id: cmd: run-or-raise app_id (term app_id cmd);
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
      k = cmd "Search" "firefox --new-tab https://kagi.com";
      o = submenu "Orga" {
        t = cmd "Tasks" (link "https://todo.darmstadt.ccc.de/projects/33/kanban");
        i = cmd "Inbox" (run-or-raise "inbox" "inbox --window");
        c = cmd "Checklisten" (link "https://todo.darmstadt.ccc.de/projects/-4/list");
        k = cmd "Kalendar" (
          run-or-raise-term "ikhal" (
            pkgs.writeShellScript "ikhal-filtered" "ikhal -d 'Importierte Termine' -d 'Externe Termine'"
          )
        );
        n = cmd "Notes" (link "https://notes.maralorn.de/doc/scratchpad-VEtvbVwIAT");
        m = cmd "Monatskonto" (
          term "monatskonto" "nix run ~/git/monatskonto#default -- --config ~/git/kassen-daten/config.kdl"
        );
      };

      h = submenu "Heilmann" {
        k = cmd "Klog" (run-or-raise-term "klog" "klog edit");
        c = cmd "Chat" (link "https://3.basecamp.com/3601168/projects");
        i = cmd "Issueboard" (
          link "https://github.com/orgs/heilmannsoftware/projects/17/views/5?groupedBy%5BcolumnId%5D=126215311\\&filterQuery=assignee%3A%40me+-status%3ADone"
        );
        d = cmd "Discuss" (link "https://github.com/orgs/heilmannsoftware/projects/17/views/61");
        a = cmd "Actions" (
          link "https://github.com/heilmannsoftware/connect/actions/workflows/build-connect.yml?query=actor%3Amaralorn"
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
          ssh = host: term "ssh-${host}" "kitten ssh ${host}";
        in
        {
          h = cmd "hera via vpn" (ssh "hera.vpn.maralorn.de");
          a = cmd "athene via vpn" (ssh "athene.vpn.maralorn.de");
          z = cmd "zeus via vpn" (ssh "zeus.vpn.maralorn.de");
          r = cmd "remote-builder" (ssh "remote.builder");
          b = cmd "backup-server-alpha" (ssh "backup-server-alpha");
          e = cmd "shells" (ssh "shells");
          v = cmd "bach (ved)" (ssh "bach.vocalensemble-darmstadt.de");
          n = cmd "nixbuild.net" "${pkgs.rlwrap}/bin/rlwrap ssh eu.nixbuild.net shell";
          l = cmd "athene via local network" (ssh "athene.fritz.box");
          p = cmd "hera via public v4" (ssh "hera-v4");
          s = submenu "Heilmann Software" {
            c = cmd "console" (ssh "console.heilmannsoftware.net");
            a = cmd "aws-console" (ssh "console.connect.production.heilmannsoftware.net");
            d = cmd "db-server" (ssh "db.connect.production.heilmannsoftware.net");
            h = cmd "preview-host" (ssh "preview.heilmannsoftware.net");
            p = cmd "preview" (ssh "mott@mott.preview.heilmannsoftware.net");
            i = cmd "ci-builder" (ssh "build.heilmannsoftware.net");
            b = cmd "beta-server" (ssh "beta.connect.production.heilmannsoftware.net");
            m = cmd "production-server" (ssh "app.connect.production.heilmannsoftware.net");
            t = cmd "test-server" (ssh "app.connect.staging.heilmannsoftware.net");
          };
        }
      );

      u = submenu "Sound" {
        p = cmd "Play/Pause" "${pkgs.playerctl}/bin/playerctl play-pause";
        o = cmd "Toggle Output Mute" "${pkgs.pulseaudio}/bin/pactl set-sink-mute @DEFAULT_SINK@ toggle";
        i = cmd "Toggle Input Mute" "${pkgs.pulseaudio}/bin/pactl set-source-mute @DEFAULT_SOURCE@ toggle";
        m =
          let
            mpdclient =
              host: shell "switch-mpd ${host}; ${run-or-raise-term "ncmpcpp-${host}" "ncmpcpp -h ${host}"}";
          in
          submenu "MPD" {
            l = cmd "Lokal" (mpdclient "::");
            a = cmd "Athene" (mpdclient "athene");
            o = cmd "Lounge" (mpdclient "lounge.cccda.de");
            k = cmd "Kitchen" (mpdclient "kitchen.cccda.de");
            s = cmd "Space" (mpdclient "burbon.cccda.de");
          };
        a = cmd "Ausgabe" "${lib.getExe pkgs.sink-picker} --window";
        l = cmd "Lautstärke" "pavucontrol";
      };

      a = submenu "Apps" {
        c = cmd "Config" (edit_dir "~/git/config");
        f = cmd "Files" "nautilus";
        g = submenu "Games" {
          h = cmd "Heroic Launcher" "heroic";
          s = cmd "Steam Launcher" "steam";
          w = cmd "The Witcher 3" "xdg-open heroic://launch/gog/1495134320";
          b = cmd "Baldurs Gate 3" "steam steam://rungameid/1086940";
          g = cmd "Guild Wars 2" "xdg-open heroic://launch/sideload/9gC1jhFqE9cV2xNz43ciaE";
          m = cmd "Minecraft" "prismlauncher";
          f = cmd "Factorio" "factorio";
        };
      };

      w = submenu "Web" {
        b = cmd "Firefox" "firefox";
        p = cmd "Private Browser" "firefox --private-window";
        c = cmd "Chromium" (run-or-raise "chromium-browser" "chromium");
        v = cmd "Watchfeeds" (run-or-raise-term "watchfeeds" "watchfeeds");
      };

      e = submenu "Passmenu" {
        u = cmd "Unlock" "${type-master-password}";
        p = cmd "Password" "rofi-rbw --selector fuzzel --target password";
        o = cmd "OTP" "rofi-rbw --selector fuzzel --target totp";
      };

      c = submenu "Communication" {
        m = cmd "Matrix" "element-desktop";
        a = cmd "Mail" (run-or-raise-term "mail" "mail");
        u = submenu "Mumble" {
          c = cmd "CDA" (with-mic-check "mumble mumble://maralorn@mumble.hax404.de");
          n = cmd "Nixos" (with-mic-check "mumble mumble://maralorn@lassul.us/nixos");
          d = cmd "CCC" (with-mic-check "mumble mumble://maralorn@mumble.c3pb.de");
        };
        w = cmd "Weechat" (run-or-raise-term "weechat" "weechat");
        s = cmd "Signal" (run-or-raise "signal-desktop" "signal-desktop");
        z = cmd "Zoom" (with-mic-check "zoom");
        t = cmd "Telegram" (run-or-raise "org.telegram.desktop" "Telegram");
        r = cmd "Rocket" "rocketchat-desktop";
        d = cmd "Discord" (with-mic-check "Discord");
      };

      n = cmd "Monitor" (run-or-raise-term "htop" "htop");
      N = cmd "Memory" (
        run-or-raise-term "btop-memory" "${lib.getExe pkgs.btop} --config ${btop-memory-config}"
      );

      g = cmd "Agents" (lib.getExe agent-picker);

      "1" = submenu "W17" {
        s = cmd "Strichliste" (link "https://strichliste.cccda.de/#!/user/56");
        h = cmd "Hub" (link "https://hub.cccda.de");
        u = cmd "Summer" (term "ssh-door" "ssh door@burbon.cccda.de buzzer");
        o = cmd "Open" (term "ssh-door" "ssh door@burbon.cccda.de open");
        c = cmd "Close" (term "ssh-door" "ssh door@burbon.cccda.de close");
      };

      d = cmd "Dismiss last notification" "makoctl dismiss";

      r = cmd "Record Screen" (lib.getExe toggle-screen-recording);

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

  btop-memory-config = pkgs.writeText "btop-memory.conf" ''
    shown_boxes = "mem proc"
    proc_sorting = "memory"
    proc_tree = true
    proc_aggregate = true
    save_config_on_exit = false
  '';

  my-hotkeys = pkgs.writeShellScriptBin "my-hotkeys" "${lib.getExe pkgs.wlr-which-key} ${pkgs.writeText "hotkeys.yaml" (builtins.toJSON hotkeys)}";

  toggle-screen-recording = pkgs.writeShellScriptBin "toggle-screen-recording" ''
    if pgrep -x wf-recorder > /dev/null; then
      set-timer Recording
      pkill -SIGTERM wf-recorder
    else
      AREA=$(slurp)
      OUTPUT_FILE="$HOME/recording-$(date +%Y%m%d-%H%M%S).mp4"
      set-timer Recording now
      wf-recorder -g "$AREA" -f "$OUTPUT_FILE"
    fi
  '';

  type-master-password = pkgs.writeShellScript "type-master-password" ''
    ${lib.getExe config.programs.rbw.package} get bitwarden \
      | ${lib.getExe' pkgs.coreutils "tr"} -d '\n' \
      | ${lib.getExe pkgs.wtype} -
  '';

  agent-picker = pkgs.writeShellApplication {
    name = "agent-picker";
    runtimeInputs = builtins.attrValues { inherit (pkgs) fuzzel jq niri; };
    text = ''
      shopt -s nullglob
      files=("$HOME"/.claude/agent-status/*.json)
      [ "''${#files[@]}" -gt 0 ] || exit 0
      windows=$(niri msg --json windows)
      window=$(
        for file in "''${files[@]}"; do
          jq -c 'objects' "$file" 2>/dev/null || true
        done |
          jq -n -r --argjson windows "$windows" '
            ($windows | map(select(.pid != null) | {key: (.pid | tostring), value: .id}) | from_entries) as $byPid
            | [inputs | . + {window: $byPid[.kittyPid | tostring]} | select(.window != null)]
            | group_by(.window)
            | map(max_by(.since))
            | sort_by({waiting: 0, busy: 1, background: 2, idle: 3}[.state], .since)
            | .[]
            | "\(.window)\t\({waiting: "●", busy: "◐", background: "◔", idle: "○"}[.state]) \(.cwd | split("/") | last)  \(.name // .prompt // "")"
          ' |
          fuzzel --dmenu --only-match --no-run-if-empty --with-nth=2 --accept-nth=1 --prompt 'agent '
      ) || exit 0
      [ -n "$window" ] || exit 0
      niri msg action focus-window --id "$window"
    '';
  };

in
{
  home.packages = [
    my-hotkeys
    toggle-screen-recording
  ];
}
