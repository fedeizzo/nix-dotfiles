{ inputs, self, ... }:

let
  system-overlays = {
    default = import ../../../overlays {
      inherit inputs;
    };
    nix-topology = inputs.nix-topology.overlays.default;
  };
in
{
  flake.nixosConfigurations.kronos = inputs.nixpkgs.lib.nixosSystem rec {
    system = "x86_64-linux";

    specialArgs = {
      inherit inputs self;
      hostname = "kronos";
      username = "titan";
      pkgs-unstable = import inputs.nixpkgs-unstable { inherit system; };
      inherit system-overlays;
    };

    modules = [
      self.modules.nixos.kronos
    ];
  };

  # GMKtec EVO-X5 Pro (Ryzen AI Max+ PRO 495 "Strix Halo", 192 GB): compute node
  # built like forge, only llama-swap for now. Runs on Wi-Fi only.
  flake.modules.nixos.kronos = {
    imports = [
      inputs.self.modules.nixos.strix-halo
      inputs.self.modules.nixos.server
      inputs.self.modules.nixos.ephemeral-root

      inputs.self.modules.nixos.misc
      inputs.self.modules.nixos.nix
      inputs.self.modules.nixos.shared-builds
      inputs.self.modules.nixos.metrics-exporters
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
      inputs.self.modules.nixos.llama-swap
      inputs.self.modules.nixos.llama-swap-ds41
    ];

    # The OS sees ~188 GiB (512 MiB VRAM carve-out): give the iGPU 180 GiB,
    # leaving ~8 GiB for the OS (gttsize=184320 MiB, pages_limit=47185920).
    fi.strix-halo.gpuMemoryGiB = 180;
    # llama-swap model budget: 187.9 GiB total, ~8 GiB left to the OS.
    fi.llama-swap.memoryBudgetGiB = 180;

    system.stateVersion = "26.11";
  };
}
