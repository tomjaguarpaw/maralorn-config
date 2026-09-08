{ config, pkgs, ... }:
{
  environment.systemPackages =
    let
      # script from:
      # https://nixos.org/manual/nixos/stable/index.html#module-postgresql
      # 1) bump toVersion; rebuild
      # 2) run this script
      # 3) bump postgres; rebuild
      # 4) run vacuumdb --all --analyze-in-stages; delete_old_cluster.sh from the new data dir.
      toVersion = "18"; # Bump this when there is a new version.
      new_package = "postgresql_${toVersion}";
    in
    [
      (pkgs.writeScriptBin "upgrade-pg-cluster" ''
        set -eux

        NEWDATA="/var/lib/postgresql/${toVersion}"
        NEWBIN="${pkgs.${new_package}}/bin"
        OLDDATA="${config.services.postgresql.dataDir}"
        OLDBIN="${config.services.postgresql.package}/bin"

        # pg_upgrade aborts unless the new cluster agrees with the old one on template
        # locale, encoding and data checksums, so read those off the old cluster while
        # it is still running. Since postgres 18 initdb turns checksums on by default,
        # a cluster created before that needs them switched back off.
        old_template() {
          sudo -u postgres "$OLDBIN/psql" -d postgres -Atc \
            "select $1 from pg_database where datname = 'template0'"
        }
        COLLATE="$(old_template "datcollate")"
        CTYPE="$(old_template "datctype")"
        ENCODING="$(old_template "pg_encoding_to_char(encoding)")"
        if [ "$(sudo -u postgres "$OLDBIN/pg_controldata" -D "$OLDDATA" |
                awk -F': +' '/^Data page checksum version/ { print $2 }')" = 0 ]; then
          CHECKSUMS=--no-data-checksums
        else
          CHECKSUMS=--data-checksums
        fi

        systemctl stop postgresql

        install -d -m 0700 -o postgres -g postgres "$NEWDATA"
        # pg_upgrade writes its logs and delete_old_cluster.sh into the working directory.
        cd "$NEWDATA"
        sudo -u postgres "$NEWBIN/initdb" -D "$NEWDATA" \
          --lc-collate="$COLLATE" --lc-ctype="$CTYPE" --encoding="$ENCODING" "$CHECKSUMS"

        sudo -u postgres "$NEWBIN/pg_upgrade" \
          --old-datadir "$OLDDATA" --new-datadir "$NEWDATA" \
          --old-bindir "$OLDBIN" --new-bindir "$NEWBIN" \
          "$@"
      '')
    ];
}
