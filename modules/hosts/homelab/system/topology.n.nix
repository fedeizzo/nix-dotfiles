{
  flake.modules.nixos.homelab = { config, lib, ... }: {
    topology.self = {
      # Keep the card readable: the backup path lists and Traefik's router list are
      # longer than everything else together.
      services = lib.genAttrs [ "restic-backup-backblaze" "restic-backup-local" "traefik" ]
        (_: { details = lib.mkForce { }; });

      name = "Homelab";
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
