flake-inputs:
{
  config,
  mylib,
  ...
}:
{
  imports = [
    (flake-inputs.secrets.lib.vpn "zeus")
    "${flake-inputs.nixos-hardware}/common/gpu/amd/sea-islands"
  ]
  ++ mylib.nixFromDirs [
    ./../../roles/all
    ./../../roles/clients
    ./../../roles/zeus
    ./../../roles/impermanent
    ./../../roles/beefs
    ./../../roles/metal
  ];

  networking.hostId = "2275621a";

  myOptions.local.syncthing.root = "/disk/persist/home/maralorn/media";

  services.syncthing = {
    configDir = "/disk/persist/syncthing";
    cert = config.age.secrets."syncthing/zeus/cert.pem".path;
    key = config.age.secrets."syncthing/zeus/key.pem".path;
  };

  system.stateVersion = "21.05";
}
