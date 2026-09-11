flake-inputs:
{ mylib, ... }:
{
  imports = [
    flake-inputs.nixos-hardware.nixosModules.lenovo-thinkpad
    (flake-inputs.secrets.lib.vpn "hephaistos")
  ]
  ++ mylib.nixFromDirs [
    ../../roles/hephaistos
    ../../roles/clients
    ../../roles/laptops
    ../../roles/not-home
    ../../roles/all
    ../../roles/impermanent
    ../../roles/zfs
    ../../roles/beefs
    ../../roles/metal
  ];

  networking = {
    hostName = "hephaistos";
    hostId = "f593e579";
  };

  myOptions.local.syncthing.root = "/home/maralorn/media";
  services.syncthing.dataDir = "/home/maralorn/media";

  system.stateVersion = "23.05";
}
