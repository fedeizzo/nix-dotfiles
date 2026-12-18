# Shared binary cache between the server hosts.
# Each host serves its store with harmonia, and substitutes from its peers first,
# so a derivation built on one host (e.g. during deploy-all) is downloaded by the others.
# All hosts sign with the same key (servers-cache-1).
{
  flake.modules.nixos.shared-builds = { config, lib, hostname, ... }:
    let
      # Peers are reached over the tailnet by MagicDNS name (tailscale-server module).
      peers = lib.filter (name: name != hostname) (lib.attrNames config.fi.fleet);
      harmoniaPort = toString 5000;
    in
    {
      sops.secrets.nix-cache-signing-key = {
        sopsFile = ./shared-builds-servers-secrets.yaml;
        key = "nix-cache-signing-key";
      };

      nix.settings = {
        substituters = map (name: "http://${name}.ts.fedeizzo.dev:${harmoniaPort}?priority=30") peers;
        trusted-public-keys = [ "servers-cache-1:KcMRk7/jrItDgidcO3ysRODW6vMpXZE3tet5+C3R7MQ=" ];
        # Don't hang on a peer that is down.
        connect-timeout = 5;
      };

      services.harmonia.cache = {
        enable = true;
        signKeyPaths = [ config.sops.secrets.nix-cache-signing-key.path ];
        settings.bind = "[::]:${harmoniaPort}";
      };

      # Open on the tailnet only; the Headscale ACL limits it to tag:server.
      networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ (lib.toInt harmoniaPort) ];
    };
}
