import ../zfs-disko-config.nix {
  hostName = "athene";
  device = "/dev/disk/by-id/ata-Samsung_SSD_870_QVO_4TB_S5STNJ0W103706V";
  swapSize = "16G";
}
