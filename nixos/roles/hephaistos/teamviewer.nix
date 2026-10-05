{ pkgs, lib, ... }:
{
  services.teamviewer.enable = true;
  systemd.services.teamviewerd.environment.PATH = lib.mkForce "${
    lib.makeBinPath [ pkgs.coreutils ]
  }:/run/wrappers/bin";
  environment.persistence.snapshoted.directories = [ "/var/lib/teamviewer" ];
}
