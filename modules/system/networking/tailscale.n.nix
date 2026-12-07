{
  flake.modules.nixos.tailscale = { username, ... }: {
    services.tailscale = {
      enable = true;
      extraSetFlags = [
        "--netfilter-mode=nodivert"
        # Let the desktop user drive tailscaled (switch tailnets, up/down) without root,
        # e.g. from the DMS Dankscale widget.
        "--operator=${username}"
        # Tailnet MagicDNS is for servers only; this device keeps its own DNS.
        "--accept-dns=false"
        # Internal services live on homelab's audience IPs, advertised as a subnet route.
        "--accept-routes"
      ];
    };

    # Required for tailscale exit nodes and subnet routing
    networking.firewall.checkReversePath = "loose";
  };
}
