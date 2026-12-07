{
  flake.modules.nixos.networking = { hostname, ... }: {
    networking = {
      hostName = hostname;
      networkmanager.enable = true;
      useDHCP = false;
      # Servers by tailnet IP: works at home and away (deploy-rs, ssh), and gives servers their
      # <host>.ts.fedeizzo.dev names without MagicDNS, so no host's DNS depends on tailscaled.
      # Stable while the node stays registered in Headscale; after a re-registration update these
      # (DISASTER_RECOVERY.md).
      # IPv6 too: otherwise AAAA lookups fall through to public DNS, where the proxied Cloudflare
      # wildcard *.fedeizzo.dev answers for any name.
      extraHosts = ''
        100.64.0.5 homelab homelab.ts.fedeizzo.dev
        100.64.0.3 forge forge.ts.fedeizzo.dev
        100.64.0.4 kronos kronos.ts.fedeizzo.dev
        fd7a:115c:a1e0::5 homelab homelab.ts.fedeizzo.dev
        fd7a:115c:a1e0::3 forge forge.ts.fedeizzo.dev
        fd7a:115c:a1e0::4 kronos kronos.ts.fedeizzo.dev
      '';
    };
  };
}
