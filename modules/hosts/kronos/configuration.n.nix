{ inputs, self, ... }:

{
  flake.nixosConfigurations.kronos = self.lib.mkNixos {
    hostname = "kronos";
    username = "titan";
  };

  # GMKtec EVO-X5 Pro (Ryzen AI Max+ PRO 495 "Strix Halo", 192 GB): compute node
  # built like forge, only llama-swap for now. Runs on Wi-Fi only.
  flake.modules.nixos.kronos = { pkgs, ... }: {
    imports = [
      inputs.self.modules.nixos.strix-halo
      inputs.self.modules.nixos.server
      inputs.self.modules.nixos.ephemeral-root

      inputs.self.modules.nixos.misc
      inputs.self.modules.nixos.nix
      inputs.self.modules.nixos.shared-builds
      inputs.self.modules.nixos.metrics-exporters
      inputs.self.modules.nixos.journal-shipper
      inputs.self.modules.nixos.tailscale-server
      inputs.self.modules.nixos.security
      inputs.self.modules.nixos.disk
      inputs.self.modules.nixos.power
      inputs.self.modules.nixos.hardware
      inputs.self.modules.nixos.boot
      inputs.self.modules.nixos.zsh

      inputs.self.modules.nixos.networking
      inputs.self.modules.nixos.sops
      inputs.self.modules.nixos.environment
      inputs.self.modules.nixos.persistent

      inputs.self.modules.nixos.starship

      inputs.self.modules.nixos.fi-services
      inputs.self.modules.nixos.comin
      inputs.self.modules.nixos.llama-swap
      inputs.self.modules.nixos.llama-swap-ds41
      inputs.self.modules.nixos.llama-swap-nemochonk
      inputs.self.modules.nixos.llama-swap-flash-next
      inputs.self.modules.nixos.llama-swap-qwen27b
      inputs.self.modules.nixos.llama-swap-qwen4-q8
      inputs.self.modules.nixos.llama-swap-clef-2
    ];

    # MemTotal is 192385 MiB (512 MiB VRAM carve-out); leaves 4 GiB for the OS.
    fi.strix-halo.gpuMemoryMiB = 188289;
    # llama-swap model budget: 187.9 GiB total, ~8 GiB left to the OS.
    fi.llama-swap.memoryBudgetGiB = 180;

    fi.comin-guard.units = [ "llama-swap.service" ];

    # Same limits as forge (mW), set through ryzen_smu: the SMU otherwise keeps the BIOS limits.
    systemd.services.ryzenadj-limits = {
      description = "Set STAPM/PPT power limits through ryzen_smu";
      wantedBy = [ "multi-user.target" ];
      after = [ "systemd-modules-load.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      script = "${pkgs.ryzenadj}/bin/ryzenadj --stapm-limit=120000 --slow-limit=140000 --fast-limit=160000";
    };

    system.stateVersion = "26.11";
  };
}
