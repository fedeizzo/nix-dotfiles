{
  flake.modules.nixos.disko-x1-nano = { lib, pkgs, username, inputs, ... }:

    let
      # mtime = "30"; # monthly
      mtime = "7"; # weekly
      # mtime = "1"; # daily
    in
    {
      imports = [ inputs.disko.nixosModules.disko ];

      disko.devices = {
        disk = {
          main = {
            type = "disk";
            device = "/dev/nvme0n1";
            content = {
              type = "gpt";
              partitions = {
                ESP = {
                  label = "boot";
                  name = "ESP";
                  size = "512M";
                  type = "EF00";
                  content = {
                    type = "filesystem";
                    format = "vfat";
                    mountpoint = "/boot";
                    mountOptions = [ "umask=0077" ];
                  };
                };
                luks = {
                  size = "100%";
                  label = "cryptroot";
                  content = {
                    type = "luks";
                    name = "cryptroot";
                    settings = {
                      allowDiscards = true;
                      bypassWorkqueues = true;
                    };
                    content = {
                      type = "btrfs";
                      extraArgs = [ "-L" "nixos" "-f" ];
                      subvolumes = {
                        "/root" = {
                          mountpoint = "/";
                          mountOptions = [ "subvol=root" "noautodefrag" "space_cache=v2" "noatime" "compress=zstd:3" "ssd" "discard" ];
                        };
                        "/nix" = {
                          mountpoint = "/nix";
                          mountOptions = [ "subvol=nix" "noautodefrag" "space_cache=v2" "noatime" "compress=zstd:3" "ssd" "discard" ];
                        };
                        "/var/log" = {
                          mountpoint = "/var/log";
                          mountOptions = [ "subvol=var/log" "noautodefrag" "space_cache=v2" "noatime" "compress=zstd:3" "ssd" "discard" ];
                        };
                        "/var/lib/sops" = {
                          mountpoint = "/var/lib/sops";
                          mountOptions = [ "subvol=var/lib/sops" "noautodefrag" "space_cache=v2" "noatime" "compress=zstd:3" "ssd" "discard" ];
                        };
                        "/persist" = {
                          mountpoint = "/persist";
                          mountOptions = [ "subvol=persist" "noautodefrag" "space_cache=v2" "noatime" "compress=zstd:3" "ssd" "discard" ];
                        };
                      };
                    };
                  };
                };
              };
            };
          };
        };
      };

      # Scripted initrd was removed in NixOS 26.11: wipe root from a systemd initrd unit
      # (same as modules/system/storage/ephemeral-root.n.nix).
      boot.initrd.systemd.services.btrfs-wipe-root = {
        description = "Wipe and recreate BTRFS root subvolume";
        wantedBy = [ "initrd.target" ];
        requires = [ "dev-mapper-cryptroot.device" ];
        after = [ "dev-mapper-cryptroot.device" ];
        before = [ "sysroot.mount" ];
        unitConfig.DefaultDependencies = "no";
        serviceConfig.Type = "oneshot";
        script = ''
          mkdir -p /btrfs_tmp
          mount -t btrfs /dev/mapper/cryptroot /btrfs_tmp

          if [[ -e /btrfs_tmp/root ]]; then
              mkdir -p /btrfs_tmp/old_roots
              timestamp=$(${pkgs.coreutils}/bin/date --date="@$(${pkgs.coreutils}/bin/stat -c %Y /btrfs_tmp/root)" "+%Y-%m-%-d_%H:%M:%S")
              ${pkgs.coreutils}/bin/mv /btrfs_tmp/root "/btrfs_tmp/old_roots/$timestamp"
          fi

          delete_subvolume_recursively() {
              IFS=$'\n'
              for i in $(${pkgs.btrfs-progs}/bin/btrfs subvolume list -o "$1" | ${pkgs.coreutils}/bin/cut -f 9- -d ' '); do
                  delete_subvolume_recursively "/btrfs_tmp/$i"
              done
              ${pkgs.btrfs-progs}/bin/btrfs subvolume delete "$1"
          }

          for i in $(${pkgs.findutils}/bin/find /btrfs_tmp/old_roots/ -maxdepth 1 -mtime +${mtime}); do
              delete_subvolume_recursively "$i"
          done

          ${pkgs.btrfs-progs}/bin/btrfs subvolume create /btrfs_tmp/root
          umount /btrfs_tmp
        '';
      };
      fileSystems = {
        "/persist".neededForBoot = true;
        "/var/log".neededForBoot = true;
        "/var/lib/sops".neededForBoot = true;
      };
    };
}
