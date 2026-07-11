{
  config,
  mylib,
  ...
}:
{
  home-manager = {
    backupFileExtension = "home-manager-backup";
    useGlobalPkgs = true;
    useUserPackages = true;
    extraSpecialArgs = {
      inherit mylib;
    };
    users.maralorn = {
      imports = [
        (import ./../../../home-manager/machines.nix mylib).${config.networking.hostName}
      ];
    };
  };
  # Make sure config is in place before user services get started.
  systemd.services.home-manager-maralorn.before = [ "user@1000.service" ];
}
