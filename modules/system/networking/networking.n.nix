{
  flake.modules.nixos.networking = { config, lib, hostname, ... }: {
    networking = {
      hostName = hostname;
      networkmanager.enable = true;
      useDHCP = false;
      # Servers by tailnet IP: works at home and away (deploy-rs, ssh), and gives servers their
      # <host>.ts.fedeizzo.dev names without MagicDNS, so no host's DNS depends on tailscaled.
      # Addresses come from the fleet constants (modules/core/fleet.nix).
      # IPv6 too: otherwise AAAA lookups fall through to public DNS, where the proxied Cloudflare
      # wildcard *.fedeizzo.dev answers for any name.
      extraHosts = lib.concatStrings (lib.concatMap
        (family: lib.mapAttrsToList (name: s: "${s.${family}} ${name} ${name}.ts.fedeizzo.dev\n") config.fi.fleet)
        [ "ipv4" "ipv6" ]);
    };
  };
}
