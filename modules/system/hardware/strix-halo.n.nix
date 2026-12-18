# AMD Ryzen AI Max "Strix Halo" boards (Framework Desktop 128 GB, GMKtec EVO-X5 Pro 192 GB).
# Shared by every host built on this board: homelab, forge, kronos (GMKtec EVO-X5 Pro).
{
  flake-file.inputs.nixos-hardware.url = "github:NixOS/nixos-hardware/master";
  flake-file.inputs.nix-amd-ai.url = "github:noamsto/nix-amd-ai";

  flake.modules.nixos.strix-halo = { inputs, pkgs, lib, config, pkgs-unstable, ... }: {
    imports = [
      inputs.nixos-hardware.nixosModules.framework-desktop-amd-ai-max-300-series

      # ryzen_smu: SMU/PM table access (/sys/kernel/ryzen_smu_drv). Same as
      # hardware.cpu.amd.ryzen-smu.enable, with a patched package: upstream (d298366) knows PM
      # table 0x64010C and 0x64020C only, and kronos (PRO 495, SMU v100.129.0) reports
      # 0x64020E. Without a known version the PM table is disabled and ryzenadj fails to init.
      # Same size as 0x64020C, not published by AMD: check `ryzenadj --info` reads back the
      # limits set by ryzenadj-limits.
      ({ config, ... }: let
        ryzen-smu = config.boot.kernelPackages.ryzen-smu.overrideAttrs (old: {
          postPatch = (old.postPatch or "") + ''
            substituteInPlace smu.c --replace-fail "    case 0x64020C:" "    case 0x64020C:
                case 0x64020E:"
          '';
        });
      in {
        boot.kernelModules = [ "ryzen-smu" ];
        boot.extraModulePackages = [ ryzen-smu ];
        environment.systemPackages = [ ryzen-smu ];
      })

      # GPU share of the unified memory, per host (boards ship with 128 or 192 GB).
      ({ config, lib, ... }:
        let
          gib = config.fi.strix-halo.gpuMemoryGiB;
          mib = gib * 1024;
        in
        {
          options.fi.strix-halo.gpuMemoryGiB = lib.mkOption {
            type = lib.types.ints.positive;
            default = 124;
            description = ''
              Unified memory the iGPU may use, in GiB. Sets `amdgpu.gttsize` (MiB)
              and `ttm.pages_limit` (4 KiB pages) to the same size. Leave at least
              4 GiB of the RAM the OS sees for the OS itself.
            '';
          };

          config.boot.kernelParams = [
            "amdgpu.gttsize=${toString mib}" # Caps GPU unified memory
            "ttm.pages_limit=${toString (mib * 256)}" # Caps pinned memory; 256 × 4 KiB pages per MiB
          ];
        })
    ];

    nixpkgs.config = {
      rocmSupport = true;
      hostPlatform = "x86_64-linux";
    };

    boot = {
      loader.efi.canTouchEfiVariables = true;

      initrd = {
        availableKernelModules = [
          "nvme"
          "xhci_pci"
          "thunderbolt"
          "usbhid"
          "uas"
          "sd_mod"
        ];
        kernelModules = [ "amdgpu" ];
      };
      kernelModules = [ "kvm-amd" ];
      kernelParams = [
        "nohibernate"
        # amdgpu.gttsize / ttm.pages_limit come from fi.strix-halo.gpuMemoryGiB
        # (default 124 GiB: 126976 MiB, 32505856 × 4 KiB pages; leaves 4 GiB for the OS on 128 GB boards).
        # "amd_iommu=off" # Disables IOMMU for lower latency
        "amd_iommu=on" # Required for XDNA / NPU SVA binding, required for NPU
        "iommu=pt"     # Passthrough mode for better performance, required for NPU
      ];
    };

    hardware = {
      bluetooth = {
        # mkForce: since NixOS 26.11 the home-assistant module enables bluetooth whenever a
        # bluetooth-capable component (default_config, esphome, ...) is in use.
        enable = lib.mkForce false;
        powerOnBoot = false;
      };
      enableRedistributableFirmware = true;

      amdgpu.initrd.enable = true;
      cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
      graphics = {
        enable = true;
      };
    };

    powerManagement.cpuFreqGovernor = lib.mkDefault "performance";

    systemd.tmpfiles.rules = [
      "L+    /opt/rocm/hip   -    -    -     -    ${pkgs.rocmPackages.clr}"
    ];

    services.tuned = {
      enable = true;
      profiles = {
        strix-halo = {
          main = {
            include = "accelerator-performance";
          };
        };
      };
    };

    systemd.services.tuned-set-profile = {
      description = "Set TuneD profile";
      after = [ "tuned.service" ];
      wantedBy = [ "multi-user.target" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs-unstable.tuned}/bin/tuned-adm profile accelerator-performance";
      };
    };

    environment.systemPackages = with pkgs; [
      amdgpu_top
      tpm2-tss
      # rocmPackages.amdsmi
      rocmPackages.rocm-smi
      rocmPackages.rocminfo
      btop-rocm
    ];
  };
}
