{ device, ... }:
{
  disko.devices = {
    disk.nixos-athene = {
      type = "disk";
      inherit device;
      content = {
        type = "gpt";
        partitions = {
          ESP = {
            priority = 1;
            type = "EF00"; # EFI system partition
            size = "1G";
            content = {
              type = "filesystem";
              format = "vfat";
              mountpoint = "/efi";
              mountOptions = [
                "defaults"
                "noatime"
              ];
            };
          };
          swap = {
            priority = 2;
            type = "8200"; # Linux swap
            size = "16G";
            content = {
              type = "swap";
              randomEncryption = true;
            };
          };
          system-vault = {
            priority = 3;
            type = "8309"; # Linux LUKS
            size = "100%"; # Uses rest of disk
            content = {
              type = "luks";
              # LUKS2 defaults on nixos are sane and use argon2id
              name = "crypted-root-fs";
              extraOpenArgs = [ "--allow-discards" ];
              settings.allowDiscards = true;
              content = {
                type = "btrfs";
                subvolumes = {
                  "/disk" = { };
                  "/disk/persist" = {
                    mountOptions = [
                      "compress=zstd"
                      "noatime"
                    ];
                    mountpoint = "/disk/persist";
                  };
                  "/disk/volatile" = {
                    mountOptions = [
                      "compress=zstd"
                      "noatime"
                    ];
                    mountpoint = "/disk/volatile";
                  };
                  "/nix" = {
                    mountpoint = "/nix";
                    mountOptions = [
                      "compress=zstd"
                      "noatime"
                    ];
                  };
                };
              };
            };
          };
        };
      };
    };
    nodev."/" = {
      fsType = "tmpfs";
      mountOptions = [
        "defaults"
        "mode=755"
      ];
    };
  };
}
