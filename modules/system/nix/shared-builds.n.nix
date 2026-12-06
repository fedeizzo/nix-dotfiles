# Shared binary cache between the server hosts.
# Each host serves its store with harmonia, and substitutes from its peers first,
# so a derivation built on one host (e.g. during deploy-all) is downloaded by the others.
# All hosts sign with the same key (servers-cache-1).
{
  flake.modules.nixos.shared-builds = { config, lib, hostname, ... }:
    let
      hosts = {
        homelab = "192.168.1.65";
        forge = "192.168.1.89";
        kronos = "192.168.1.90";
      };
      peers = lib.attrValues (lib.filterAttrs (name: _: name != hostname) hosts);
      harmoniaPort = toString 5000;
    in
    {
      sops.secrets.nix-cache-signing-key = {
        sopsFile = ./shared-builds-servers-secrets.yaml;
        key = "nix-cache-signing-key";
      };

      nix.settings = {
        substituters = map (ip: "http://${ip}:${harmoniaPort}?priority=30") peers;
        trusted-public-keys = [ "servers-cache-1:KcMRk7/jrItDgidcO3ysRODW6vMpXZE3tet5+C3R7MQ=" ];
        # Don't hang on a peer that is down.
        connect-timeout = 5;
      };

      services.harmonia.cache = {
        enable = true;
        signKeyPaths = [ config.sops.secrets.nix-cache-signing-key.path ];
        settings.bind = "[::]:${harmoniaPort}";
      };

      # Only the peers may reach the cache.
      networking.firewall = {
        extraCommands = lib.concatMapStrings (ip: ''
          iptables -A nixos-fw -p tcp -s ${ip} --dport ${harmoniaPort} -j nixos-fw-accept
        '') peers;
        extraStopCommands = lib.concatMapStrings (ip: ''
          iptables -D nixos-fw -p tcp -s ${ip} --dport ${harmoniaPort} -j nixos-fw-accept || true
        '') peers;
      };
    };
}
