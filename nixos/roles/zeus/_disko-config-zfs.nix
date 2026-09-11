import ../zfs-disko-config.nix {
  hostName = "zeus";
  device = "/dev/disk/by-id/nvme-SAMSUNG_MZVL21T0HCLR-00B00_S676NF0R402858";
  swapSize = "32G";
}
