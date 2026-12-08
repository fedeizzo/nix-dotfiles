{
  flake.modules.homeManager.cli-net = { pkgs, lib, ... }: {
    home.packages = with pkgs; [
      hurl
    ] ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      openssh
      openssl
      gnutls
      w3m
      rclone
    ];
  };
}
