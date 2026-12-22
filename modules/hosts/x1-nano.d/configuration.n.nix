{ inputs, self, ... }:

{
  flake.nixosConfigurations.oven = self.lib.mkNixos {
    hostname = "oven";
    username = "oven";
    module = "x1-nano";
  };

  flake.modules.nixos.x1-nano = { modulesPath, ... }: {
    imports = [
      (modulesPath + "/installer/scan/not-detected.nix")

      inputs.self.modules.nixos.bluetooth
      inputs.self.modules.nixos.boot
      inputs.self.modules.nixos.disk
      inputs.self.modules.nixos.disko-x1-nano
      inputs.self.modules.nixos.desktop-environment
      inputs.self.modules.nixos.environment
      inputs.self.modules.nixos.hardware
      inputs.self.modules.nixos.misc
      inputs.self.modules.nixos.networking
      inputs.self.modules.nixos.persistent
      inputs.self.modules.nixos.power
      inputs.self.modules.nixos.security
      inputs.self.modules.nixos.user
      inputs.self.modules.nixos.media
      inputs.self.modules.nixos.zsh
      inputs.self.modules.nixos.nh
      inputs.self.modules.nixos.nix
      inputs.self.modules.nixos.remote-builds
      inputs.self.modules.nixos.solaar
      inputs.self.modules.nixos.sops
      inputs.self.modules.nixos.tailscale
      inputs.self.modules.nixos.ai-tools
      inputs.self.modules.nixos.steam
    ];

    system.stateVersion = "26.11";
  };
}
