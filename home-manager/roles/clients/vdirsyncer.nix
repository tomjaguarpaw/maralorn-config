{
  pkgs,
  lib,
  config,
  mylib,
  ...
}:
let
  restartSec = 60;
  addressbooks = pkgs.privateValue [ ] "addressbooks";
  calendars = pkgs.privateValue [ ] "calendars";
  mkConfig =
    config:
    (pkgs.formats.ini { }).generate "vdirsyncer-config" (
      lib.mapAttrs (_: lib.mapAttrs (_: builtins.toJSON)) config
    );
  remoteConfig = rec {
    caldav =
      {
        url,
        username,
        passwordPath,
      }:
      readOnly: {
        inherit url;
        inherit username;
        "password.fetch" = [
          "command"
          (lib.getExe config.programs.rbw.package)
          "get"
        ]
        ++ passwordPath;
        read_only = readOnly;
      };
    carddav = caldav;
    http = url: _: {
      inherit url;
    };

    google_calendar =
      {
        token_file,
        client_id,
        client_secret,
      }:
      _: { inherit token_file client_id client_secret; };
    google_contacts = google_calendar;
  };
  mkCalendar =
    {
      name,
      credentials,
      collections ? [
        "from a"
        "from b"
      ],
      type ? "caldav",
      readOnly ? false,
    }:
    let
      pairName = "${name}_calendar";
      remoteName = "${pairName}_remote";
      localName = "${pairName}_local";
    in
    {
      "pair ${pairName}" = {
        a = localName;
        b = remoteName;
        inherit collections;
        conflict_resolution = "b wins";
        metadata = [ "color" ];
      };
      "storage ${localName}" = {
        type = "filesystem";
        path = "~/.calendars/${name}/";
        fileext = ".ics";
      };
      "storage ${remoteName}" = {
        inherit type;
      }
      // remoteConfig.${type} credentials readOnly;
    };
  mkAddressbook =
    {
      name,
      credentials,
      collections ? [
        "from a"
        "from b"
      ],
      type ? "carddav",
      readOnly ? false,
    }:
    let
      pairName = "${name}_contacts";
      remoteName = "${pairName}_remote";
      localName = "${pairName}_local";
    in
    {
      "pair ${pairName}" = {
        a = localName;
        b = remoteName;
        inherit collections;
        conflict_resolution = "b wins";
      };
      "storage ${localName}" = {
        type = "filesystem";
        path = "~/.contacts/${name}/";
        fileext = ".vcf";
      };
      "storage ${remoteName}" = {
        inherit type;
      }
      // remoteConfig.${type} credentials readOnly;
    };
  mkCopy =
    from: to:
    pkgs.writeShellScript "copy-calendar" ''
      set -ex
      cd ~/.calendars
      temp_source=$(mktemp -d)
      ${lib.getExe pkgs.rsync} -a ${lib.concatMapStringsSep " " (x: "'${x}/'") from} "$temp_source"/
      ${lib.getExe pkgs.rsync} -a --delete "$temp_source"/ '${to}/'
      rm -rf "$temp_source"
    '';
  sync = pkgs.writeShellScript "vdirsync" ''
    set -ex
    ${lib.getExe pkgs.vdirsyncer} sync
    ${mkCopy [
      "chorcloud/Mathechor"
      "konzertmeister/Konzertmeister"
      "feiertage/Feiertage"
      "ferien/Ferien"
      "bundescloud/Kreisverband"
      "bundescloud/SR"
      "google/HS"
      "geschwisterschaft/Geschwisterschaft"
    ] "nextcloud/Externe Termine"}
    ${mkCopy [
      "konzertmeister/Konzertmeister"
      "feiertage/Feiertage"
      "ferien/Ferien"
      "cccda_intern/CCCDA Intern"
      "cccda_public/CCCDA Public"
    ] "nextcloud/Importierte Termine"}
    ${lib.getExe pkgs.vdirsyncer} sync "nextcloud_calendar/importierte-termine" "nextcloud_calendar/externe-termine"
  '';
in
{
  xdg.configFile."vdirsyncer/config".source = mkConfig (
    pkgs.lib.foldr (a: b: a // b) { general.status_path = "~/.vdirsyncer/status"; } (
      map mkCalendar calendars ++ map mkAddressbook addressbooks
    )
  );
  home.packages = [ pkgs.vdirsyncer ];

  systemd.user = {
    services.watch-vdir = {
      Unit.Description = "Watch vdir data for changes";
      Service = {
        Environment = "PATH=${
          lib.makeBinPath [
            config.programs.rbw.package
            pkgs.coreutils
          ]
        }";
        ExecStart = toString (
          pkgs.writeShellScript "watch-vdir" ''
            while ${pkgs.coreutils}/bin/sleep 1s; do
              ${sync}
              ${pkgs.inotify-tools}/bin/inotifywait -e move,create,delete,modify -r ${config.home.homeDirectory}/.contacts ${config.home.homeDirectory}/.calendars
            done
          ''
        );
      };
      Install.WantedBy = [ "default.target" ];
    };
    services.vdirsyncer = {
      Unit.Description = "vdirsyncer sync";
      Service = {
        Type = "oneshot";
        Environment = "PATH=${
          lib.makeBinPath [
            config.programs.rbw.package
            pkgs.coreutils
          ]
        }";
        ExecStart = sync;
        Restart = "on-failure";
        RestartSec = restartSec;
      };
      Unit.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
    timers.vdirsyncer = {
      Unit.Description = "vdirsync sync timer";
      Timer.OnCalendar = "*:0/15";
      Install.WantedBy = [ "timers.target" ];
    };
  };
}
