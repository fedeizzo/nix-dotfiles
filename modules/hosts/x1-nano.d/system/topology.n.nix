{ config, ... }:

{
  flake.modules.nixos.x1-nano = { inputs, ... }: {
    imports = [ inputs.nix-topology.nixosModules.default ];
    topology.self = {
      name = "Oven";
      deviceType = "device";
      hardware.info = "X1 Nano 6th Gen";
      icon = "devices.laptop";

      interfaces.tailscale0 = {
        addresses = [ "100.64.0.1" ];
        renderer.hidePhysicalConnections = false;
        type = "wireguard";
        physicalConnections = [
          (config.lib.topology.mkConnection "homelab" "tailscale0")
        ];
      };
    };
  };
}
