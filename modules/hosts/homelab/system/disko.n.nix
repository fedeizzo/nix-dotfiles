{
  flake.modules.nixos.homelab =
    { lib, ... }:
    let
      dataKeyFile = "/persist/etc/luks/data.key";
    in
    {
      # Two NVMe drives now: pin the system disk so a disko run can never pick
      # the data disk by kernel name. disko-install's `--disk main` overrides it.
      disko.devices.disk.main.device =
        lib.mkForce "/dev/disk/by-id/nvme-WD_BLACK_SN7100_1TB_254967800768";

      disko.devices.disk.main.content.partitions.luks.content.content.subvolumes = {
        "/games" = {
          mountpoint = "/games";
          mountOptions = [
            "subvol=games"
            "noatime"
            "compress=zstd:3"
            "ssd"
            "space_cache=v2"
          ];
        };

        "/home/media" = {
          mountpoint = "/home/media";
          mountOptions = [
            "subvol=home/media"
            "noatime"
            "compress=zstd:3"
            "ssd"
            "space_cache=v2"
          ];
        };
      };

      # Secondary NVMe (Samsung 970 EVO 500GB): LUKS + btrfs mounted at /data.
      # Unlocked in stage 2 (not initrd) with a keyfile on /persist, so no extra
      # password prompt once cryptroot is open.
      # destroy = false: disko must never wipe it (see DISASTER_RECOVERY.md).
      disko.devices.disk.data = {
        type = "disk";
        destroy = false;
        device = "/dev/disk/by-id/nvme-Samsung_SSD_970_EVO_500GB_S466NX0M846012J";
        content = {
          type = "gpt";
          partitions.luks = {
            size = "100%";
            type = "8309"; # Linux LUKS
            content = {
              type = "luks";
              name = "cryptdata";
              initrdUnlock = false;
              settings = {
                keyFile = dataKeyFile;
                allowDiscards = true;
              };
              content = {
                type = "btrfs";
                extraArgs = [ "-L" "data" "-f" ];
                subvolumes."/data" = {
                  mountpoint = "/data";
                  mountOptions = [
                    "subvol=data"
                    "noatime"
                    "compress=zstd:3"
                    "ssd"
                    "space_cache=v2"
                    "nofail"
                  ];
                };
              };
            };
          };
        };
      };

      environment.etc.crypttab.text = ''
        cryptdata /dev/disk/by-partlabel/disk-data-luks ${dataKeyFile} discard,nofail
      '';
    };
}
