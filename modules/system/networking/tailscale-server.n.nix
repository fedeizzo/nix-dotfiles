# Server hosts on the self-hosted Headscale tailnet, as `tag:server`.
# Joining is a manual one-time step (no auth key in the repo); the node key then lives in
# /var/lib/tailscale, which is persisted. To join or re-join a server:
#   on the server:   tailscale up --login-server=https://headscale.fedeizzo.dev --accept-dns=false
#                    (open the printed URL and log in through Authentik)
#   on homelab:      headscale nodes list                      # find the new node's ID
#                    headscale nodes tag -i <id> -t tag:server  # move it from your user to tag:server
# Migration plan: plan.md at the repo root.
{
  flake.modules.nixos.tailscale-server = {
    services.tailscale = {
      enable = true;
      # Direct connections between nodes instead of going through a relay.
      openFirewall = true;
    };

    environment.persistence."/persist".directories = [ "/var/lib/tailscale" ];
  };
}
