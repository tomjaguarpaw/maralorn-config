{
  myOptions.server.initrd-ssh = {
    key = "/var/boot-ssh-key";
    # The trailing autoconf field (`none`) is required by systemd-network-generator
    # (systemd initrd); without it the whole ip= line fails to parse and no address
    # is configured. Device field left empty so it matches the NIC regardless of name.
    ip-config = "213.136.94.190::213.136.94.1:255.255.255.0:hera::none";
    networkingModules = [ ];
  };

  boot = {
    loader.grub = {
      enable = true;
      device = "/dev/disk/by-id/scsi-0QEMU_QEMU_HARDDISK_drive-scsi0";
    };
    supportedFilesystems = [ "exfat" ];
    initrd.luks.devices.crypted-root-fs = {
      device = "/dev/disk/by-uuid/536fe284-36f2-425c-b0c5-a737280f9470";
      preLVM = true;
      allowDiscards = true;
    };
  };
}
