{
  flake-file.inputs.nix-topology.url = "github:oddlama/nix-topology";

  flake.modules.nixos.nix = { pkgs, pkgs-unstable, system-overlays, inputs, ... }: {
    nixpkgs = {
      overlays = builtins.attrValues system-overlays ++ [
        (final: prev: {
          inherit (pkgs-unstable) rbw;
        })
        inputs.nix-topology.overlays.default
      ];
      config.allowUnfree = true;
      config.joypixels.acceptLicense = true;
    };

    nix = {
      # Flakes only: no legacy `nixos` channel for root. NIX_PATH still points at the
      # flake's nixpkgs via nixpkgs.flake.setNixPath, so `nix-shell -p` keeps working.
      channel.enable = false;
      settings = {
        trusted-users = [ "root" "nixremote" "@wheel" ];
        auto-optimise-store = true;
        substituters = [
          "https://nix-community.cachix.org"
          "https://cache.nixos.org/"
          "https://cache.numtide.com"
        ];
        trusted-public-keys = [
          "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
          "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
        ];
      };
      extraOptions = ''
        experimental-features = nix-command flakes
        keep-outputs = true
        keep-derivations = true
      '';
    };
  };
}
