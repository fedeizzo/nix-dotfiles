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
  flake.nixosConfigurations.homelab = inputs.nixpkgs.lib.nixosSystem rec {
    system = "x86_64-linux";

    specialArgs = {
      inherit inputs self;
      hostname = "homelab";
      username = "homelab";
      pkgs-unstable = import inputs.nixpkgs-unstable {
        inherit system;
        config.allowUnfree = true;
      };
      inherit system-overlays;
    };

    modules = [
      self.modules.nixos.homelab
    ];
  };

  flake.modules.nixos.homelab = {
    imports = [
      inputs.nix-topology.nixosModules.default
      inputs.authentik-nix.nixosModules.default

      inputs.self.modules.nixos.strix-halo
      inputs.self.modules.nixos.usb4-rdma
      inputs.self.modules.nixos.server
      inputs.self.modules.nixos.ephemeral-root
      inputs.self.modules.nixos.mixer
      inputs.self.modules.nixos.ai-tools

      inputs.self.modules.nixos.misc
      inputs.self.modules.nixos.nix
      inputs.self.modules.nixos.shared-builds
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

      inputs.self.modules.nixos.affine
      inputs.self.modules.nixos.authentik
      inputs.self.modules.nixos.backrest
      inputs.self.modules.nixos.blocky
      inputs.self.modules.nixos.books
      #inputs.self.modules.nixos.comin
      inputs.self.modules.nixos.dawarich
      inputs.self.modules.nixos.fedeizzo-dev
      inputs.self.modules.nixos.fi-services
      inputs.self.modules.nixos.fusion
      inputs.self.modules.nixos.garmindb
      inputs.self.modules.nixos.gatus
      inputs.self.modules.nixos.headscale
      inputs.self.modules.nixos.glance
      inputs.self.modules.nixos.grafana
      inputs.self.modules.nixos.hass
      inputs.self.modules.nixos.hermes
      inputs.self.modules.nixos.hindsight
      inputs.self.modules.nixos.collie
      inputs.self.modules.nixos.immich
      inputs.self.modules.nixos.influxdb
      inputs.self.modules.nixos.lemonade
      inputs.self.modules.nixos.llama-swap
      inputs.self.modules.nixos.llama-swap-models
      inputs.self.modules.nixos.logrotate
      inputs.self.modules.nixos.mcp
      # inputs.self.modules.nixos.n8n
      # inputs.self.modules.nixos.neo4j
      inputs.self.modules.nixos.net-worth
      inputs.self.modules.nixos.nextcloud
      inputs.self.modules.nixos.nix-dotfiles-docs
      inputs.self.modules.nixos.ntfy
      inputs.self.modules.nixos.open-webui
      inputs.self.modules.nixos.apps-pan
      inputs.self.modules.nixos.apps-pan-config
      inputs.self.modules.nixos.paperless
      inputs.self.modules.nixos.postgres
      inputs.self.modules.nixos.prometheus
      inputs.self.modules.nixos.searx
      inputs.self.modules.nixos.sparkyfitness
      inputs.self.modules.nixos.streaming
      inputs.self.modules.nixos.traefik
      inputs.self.modules.nixos.outline
      inputs.self.modules.nixos.gufo-metrics
    ];

    hardware.gufo-usb4-rdma.address = "192.168.240.1/24";
    # Framework board: usb4-h2h's AXB35-02 router instances work here too (tested 2026-12-10).
    # Recovery from a hang at boot: DISASTER_RECOVERY.md, "USB4 H2H Hang at Boot".
    hardware.gufo-usb4-rdma.h2h.enable = true;
    # tbv_perf tracepoints for #2098; idle cost is one static branch per exchange.
    hardware.gufo-usb4-rdma.profiling = true;
  };

}
