{
  flake.modules.homeManager.cli-nix = { pkgs, lib, ... }: {
    home.packages = lib.optionals pkgs.stdenv.hostPlatform.isLinux (with pkgs; [
      cachix
    ]);
  };
}
