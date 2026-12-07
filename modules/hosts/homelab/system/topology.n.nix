{
  flake.modules.nixos.homelab = { config, ... }: {
    topology.self = {
      name = "Homelab";
      deviceType = "device";
      hardware.info = "Framework Desktop";
      icon = "devices.desktop";

      interfaces.tailscale0 = {
        addresses = [ "100.64.0.5" ];
        network = "tailnet";
        type = "wireguard";
        physicalConnections = [
          (config.lib.topology.mkConnection "oven" "tailscale0")
        ];
      };
    };
  };
}
