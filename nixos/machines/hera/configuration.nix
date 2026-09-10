_:
{
  config,
  pkgs,
  mylib,
  ...
}:
let
  inherit (import ../../common.nix { inherit pkgs; }) syncthing;
in
{
  imports = [
    (import ../../roles/folder-size-exporter.nix {
      folders = [
        "/"
        "/home"
        "/home/maralorn"
        "/media"
        "/var"
        "/var/lib"
        "/var/lib/containers"
        "/var/lib/nextcloud"
        "/var/lib/nextcloud/data"
        "/var/log"
        "/var/vmail"
      ];
    })
  ]
  ++ mylib.nixFromDirs [
    ../../roles/hera
    ../../roles/not-home
    ../../roles/servers
    ../../roles/all
  ];

  services = {
    postgresql = {
      enable = true;
      package = pkgs.postgresql_18;
    };
    syncthing = {
      enable = true;
      group = "nginx";
      user = "maralorn";
      openDefaultPorts = true;
      cert = config.age.secrets."syncthing/hera/cert.pem".path;
      key = config.age.secrets."syncthing/hera/key.pem".path;
      settings = syncthing.declarativeWith [
        "zeus"
        "pegasus"
        "hephaistos"
        "athene"
      ] "/media";
    };
  };
  systemd.tmpfiles.rules = [ "Z /media 0770 maralorn nginx - -" ];

  users.users = {
    choreutes = {
      description = "choreutes";
      isNormalUser = true;
      uid = 1001;
      extraGroups = [
        "wheel"
        "systemd-journal"
      ];
      hashedPasswordFile = config.age.secrets.pam-login-password-choreutes.path;
    };
    ved-backup = {
      isNormalUser = true;
      openssh.authorizedKeys.keys = [
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDSldCn4LJcIos8PVI7PJZSM5aQ8FoDPUzMTwSHm6NUl root@bach"
      ];
    };
  };

  system.stateVersion = "18.03";
}
