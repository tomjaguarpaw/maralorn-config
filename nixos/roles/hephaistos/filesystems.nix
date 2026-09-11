{
  imports = [
    (import ../zfs-disko-config.nix {
      hostName = "hephaistos";
      device = "/dev/disk/by-id/nvme-KXG8AZNV1T02_LA_KIOXIA_84UFC2O5FV6P";
      swapSize = "32G";
    })
  ];
}
