{ inputs, self, ... }:

{
  flake.lib = {
    # Factory aspect: builds a NixOS host from its host aspect (flake.modules.nixos.<module>).
    # Every host gets the same specialArgs, so modules can rely on them.
    mkNixos =
      { hostname
      , username
      , module ? hostname
      , system ? "x86_64-linux"
      }:
      inputs.nixpkgs.lib.nixosSystem {
        inherit system;

        specialArgs = {
          inherit inputs self hostname username;
          pkgs-unstable = import inputs.nixpkgs-unstable {
            inherit system;
            config.allowUnfree = true;
          };
          system-overlays = {
            default = import ../../overlays { inherit inputs; };
            nix-topology = inputs.nix-topology.overlays.default;
          };
        };

        modules = [ self.modules.nixos.${module} self.modules.generic.fleet ];
      };
  };
}
