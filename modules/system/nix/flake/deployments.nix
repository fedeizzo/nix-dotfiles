{ inputs, self, lib, config, ... }:

{
  # One deploy-rs node per server in the fleet constants (modules/core/fleet.nix).
  flake.deploy.nodes = lib.mapAttrs
    (name: server: {
      hostname = name;
      sshUser = "root";
      sshOpts = [ ];
      magicRollback = true;
      autoRollback = true;
      fastConnection = true;
      remoteBuild = true;
      profiles.system = {
        user = "root";
        path = inputs.deploy-rs.lib.x86_64-linux.activate.nixos
          self.nixosConfigurations.${name};
      };
    } // server.deploy)
    config.fleet.servers;
}
