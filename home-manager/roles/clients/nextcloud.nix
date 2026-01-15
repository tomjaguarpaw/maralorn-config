{ lib, ... }:
{
  services.nextcloud-client = {
    startInBackground = true;
    enable = true;
  };
  systemd.user.services.nextcloud-client.Install.WantedBy = lib.mkForce [ ];
}
