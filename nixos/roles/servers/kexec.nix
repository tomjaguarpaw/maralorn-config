{ pkgs, ... }:
let
  volume = "crypted-root-fs";
  keyFile = "/etc/cryptsetup-keys.d/${volume}.key";
in
{
  systemd.services.kexec-load = {
    description = "Load the current system profile for kexec, with the LUKS key in its initrd";
    unitConfig.ConditionPathExists = keyFile;
    serviceConfig.Type = "oneshot";
    path = builtins.attrValues { inherit (pkgs) cpio zstd kexec-tools; };
    script = ''
      set -o pipefail
      umask 0077
      profile=$(readlink -f /nix/var/nix/profiles/system)
      tmp=$(mktemp --directory --tmpdir=/dev/shm kexec-initrd.XXXXXXXXXX)
      trap 'rm -rf "$tmp"' EXIT
      install -d -m 0755 "$tmp/root/etc"
      install -d -m 0700 "$tmp/root/etc/cryptsetup-keys.d"
      install -m 0400 ${keyFile} "$tmp/root/etc/cryptsetup-keys.d/"
      install -m 0600 "$profile/initrd" "$tmp/initrd"
      (cd "$tmp/root" && find etc -print0 | cpio --null --create --format=newc --owner=+0:+0) | zstd >> "$tmp/initrd"
      "$profile/append-initrd-secrets" "$tmp/initrd"
      kexec --load "$profile/kernel" --initrd="$tmp/initrd" --append="$(cat "$profile/kernel-params") init=$profile/init"
    '';
  };
}
