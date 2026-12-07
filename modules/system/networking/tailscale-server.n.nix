# Server hosts on the self-hosted Headscale tailnet, as `tag:server`.
# Joining is a manual one-time step (no auth key in the repo); the node key then lives in
# /var/lib/tailscale, which is persisted. To join or re-join a server:
#   on homelab:      headscale nodes delete --identifier <old-id>   # if re-joining: keeps the name
#   on the server:   tailscale up --login-server=https://headscale.fedeizzo.dev
#                    (open the printed URL and log in through Authentik)
#   on homelab:      headscale nodes tag -i <id> -t tag:server      # homelab: tag:server,tag:homelab
# Full steps: modules/hosts/homelab/DISASTER_RECOVERY.md ("Server Not on the Tailnet").
# Migration plan: plan.md at the repo root.
{
  flake.modules.nixos.tailscale-server = {
    services.tailscale = {
      enable = true;
      # Resolve peers by MagicDNS name (forge.ts.fedeizzo.dev, ...). Without systemd-resolved,
      # tailscaled registers 100.100.100.100 via resolvconf and forwards other names upstream.
      extraSetFlags = [ "--accept-dns=true" ];
      # Direct connections between nodes instead of going through a relay.
      openFirewall = true;
    };

    environment.persistence."/persist".directories = [ "/var/lib/tailscale" ];
  };
}
