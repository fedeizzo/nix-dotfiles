# Constants aspect: the server hosts and their tailnet addresses, in one place.
# Flake-level code (deploy-rs nodes, devshell) reads `config.fleet`; NixOS modules read
# `config.fi.fleet`, provided by the generic `fleet` aspect that mkNixos imports on every host.
# Tailnet IPs stay stable while a node stays registered in Headscale; after a re-registration
# update them here (DISASTER_RECOVERY.md, "Server Not on the Tailnet").
{ lib, config, ... }:

let
  inherit (lib) mkOption types;

  server = types.submodule {
    options = {
      ipv4 = mkOption { type = types.str; };
      ipv6 = mkOption { type = types.str; };
      # Extra deploy-rs node settings (merged over the defaults in deployments.nix).
      deploy = mkOption { type = types.attrsOf types.anything; default = { }; };
    };
  };
in
{
  options.fleet = {
    servers = mkOption {
      type = types.attrsOf server;
      description = "Server hosts by hostname, with their tailnet addresses.";
    };
    deployOrder = mkOption {
      type = types.listOf types.str;
      description = "Order used by deploy-all: homelab first, it serves the others.";
    };
  };

  config = {
    fleet = {
      servers = {
        homelab = {
          ipv4 = "100.64.0.5";
          ipv6 = "fd7a:115c:a1e0::5";
          deploy = { sudo = "doas -u"; fastConnection = false; };
        };
        forge = { ipv4 = "100.64.0.3"; ipv6 = "fd7a:115c:a1e0::3"; };
        kronos = { ipv4 = "100.64.0.4"; ipv6 = "fd7a:115c:a1e0::4"; };
      };
      deployOrder = [ "homelab" "forge" "kronos" ];
    };

    flake.modules.generic.fleet = {
      options.fi.fleet = mkOption {
        type = types.attrsOf types.anything;
        readOnly = true;
        default = config.fleet.servers;
        description = "The server hosts (modules/core/fleet.nix).";
      };
    };
  };
}
