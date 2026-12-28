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

      # Host setup for gufo: https://gufo.blog/docs/development/install/host
      # GPU share of the unified memory, per host (boards ship with 128 or 192 GB).
      ({ config, lib, ... }:
        let
          mib = config.fi.strix-halo.gpuMemoryMiB;
        in
        {
          options.fi.strix-halo.gpuMemoryMiB = lib.mkOption {
            type = lib.types.ints.positive;
            default = 123986; # homelab: MemTotal 128082 MiB
            description = ''
              Unified memory the iGPU may use, in MiB. Sets `amdgpu.gttsize` (MiB)
              and `ttm.pages_limit` (4 KiB pages) to the same size. Use MemTotal
              (/proc/meminfo, less than the installed RAM) minus 4096 MiB for the OS.
            '';
          };

          config.boot.kernelParams = [
            "amdgpu.gttsize=${toString mib}" # Caps GPU unified memory
            "ttm.pages_limit=${toString (mib * 256)}" # Caps pinned memory; 256 × 4 KiB pages per MiB
          ];

          # gufo pins its host buffers. With the default 8 MiB limit, GPU work can stall while the
          # kernel compacts memory. Covers user sessions; services set LimitMEMLOCK themselves.
          config.security.pam.loginLimits = [
            { domain = "@render"; type = "-"; item = "memlock"; value = "unlimited"; }
          ];

          # Keep the NPU out of runtime suspend: waking it adds ~110 ms to the first request.
          config.services.udev.extraRules = ''
            ACTION=="add|bind", SUBSYSTEM=="pci", DRIVER=="amdxdna", ATTR{power/control}="on"
          '';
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
        # amdgpu.gttsize / ttm.pages_limit come from fi.strix-halo.gpuMemoryMiB.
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
