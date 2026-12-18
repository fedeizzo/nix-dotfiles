{
  # RDMA (ibverbs) over the two USB4 cables between homelab and forge, through gufo's
  # NixOS module (gufo .devops/nix/usb4-rdma/, docs/two-machines.md). It brings the
  # driver from gufo's donnerkeule input. Accepted risk, as before: donnerkeule is a
  # research driver and with iommu=pt (strix-halo.n.nix) the NHIs' DMA is not
  # contained; both hosts trust each other.
  #
  # Per host: hardware.gufo-usb4-rdma.{address,h2h.enable,profiling,linkKick}.
  flake.modules.nixos.usb4-rdma = { inputs, ... }: {
    imports = [ inputs.gufo.nixosModules.usb4-rdma ];

    hardware.gufo-usb4-rdma = {
      enable = true;
      netdev.backend = "networkmanager";
      # gufo-usb4-tune and gufo-usb4-reset without a password for the server users.
      tools = {
        elevation = "doas";
        users = [ "mixer" "anvil" ];
      };
      # Over the tailnet, the Headscale ACL allows it too: perftest's QP/GID exchange
      # (18515, not authenticated) and the gufo pair's rank 0 --tp-bind port 29630 with
      # the next two (--tp-bind 100.64.0.3:29630 in the pair runs; authenticated by
      # --tp-token-file).
      firewall = {
        interfaces = [ "tailscale0" ];
        ports = [ 18515 29630 29631 29632 ];
      };
      # Ephemeral root: the marker must survive the reboot after a hang
      # (DISASTER_RECOVERY.md, "USB4 H2H Hang at Boot"). Same path as before.
      h2h.markerPath = "/persist/var/lib/usb4-h2h/attempt";
      metrics.enable = true;
    };
  };
}
