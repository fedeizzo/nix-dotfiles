{ inputs, self, ... }:

{
  flake.nixosConfigurations.forge = self.lib.mkNixos {
    hostname = "forge";
    username = "anvil";
  };

  # GMKtec EVO-X2 (Sixunited AXB35-02 board): compute node, only llama-swap for now.
  # Ideas for growing it are in docs/backlog.md.
  flake.modules.nixos.forge = { pkgs, ... }: {
    imports = [
      inputs.self.modules.nixos.strix-halo
      inputs.self.modules.nixos.usb4-rdma
      inputs.self.modules.nixos.server
      inputs.self.modules.nixos.ephemeral-root

      inputs.self.modules.nixos.misc
      inputs.self.modules.nixos.nix
      inputs.self.modules.nixos.remote-builder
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
      inputs.self.modules.nixos.llama-swap
      inputs.self.modules.nixos.llama-swap-ds41
      inputs.self.modules.nixos.llama-swap-ds41-pair
      inputs.self.modules.nixos.llama-swap-nemochonk
      inputs.self.modules.nixos.llama-swap-flash-next
      inputs.self.modules.nixos.llama-swap-qwen27b
      inputs.self.modules.nixos.llama-swap-qwen4-q8
      inputs.self.modules.nixos.llama-swap-clef-2
    ];

    # MemTotal is 126425 MiB with the current 2 GiB VRAM carve-out; leaves 4 GiB for the OS.
    # Recompute once the BIOS carve-out is 512 MiB (docs/backlog.md, "forge BIOS").
    fi.strix-halo.gpuMemoryMiB = 122329;

    hardware.gufo-usb4-rdma.address = "192.168.240.2/24";
    # Board is an AXB35-02 (the one usb4-h2h was written for); in gufo's verifiedBoards.
    hardware.gufo-usb4-rdma.h2h.enable = true;
    # tbv_perf tracepoints for #2098; idle cost is one static branch per exchange.
    hardware.gufo-usb4-rdma.profiling = true;
    # forge, not homelab, resets a router whose cable stays down: homelab (infra host)
    # never unbinds anything at runtime.
    hardware.gufo-usb4-rdma.linkKick = true;

    # The EVO-X2 BIOS exposes no PMF device (AMDI0105), so tuned's platform_profile has
    # nothing to set and the SMU keeps the BIOS limits (85/120/85 W). Set homelab's
    # "performance" limits (mW) through ryzen_smu instead. After gufo-usb4-h2h: both send SMU
    # messages, never at the same time.
    systemd.services.ryzenadj-limits = {
      description = "Set STAPM/PPT power limits through ryzen_smu";
      wantedBy = [ "multi-user.target" ];
      after = [ "systemd-modules-load.service" "gufo-usb4-h2h.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      script = "${pkgs.ryzenadj}/bin/ryzenadj --stapm-limit=120000 --slow-limit=140000 --fast-limit=160000";
    };

    system.stateVersion = "26.11";
  };
}
