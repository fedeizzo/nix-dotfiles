{
  flake.modules.homeManager.cli-media = { pkgs, lib, ... }: {
    home.packages = with pkgs; [
      ffmpeg
    ] ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      flac
      pamixer
      playerctl
    ];
  };
}
