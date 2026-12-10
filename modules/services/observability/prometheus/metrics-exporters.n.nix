# Exporters on the compute nodes (forge, kronos), scraped by Prometheus on homelab
# over the tailnet (see remoteHosts in ./prometheus.n.nix). The Headscale ACL lets
# tag:homelab reach every port of tag:server; the firewall opens them on tailscale0 only.
# llama-swap already serves /metrics on its own port, reachable the same way.
{
  flake.modules.nixos.metrics-exporters = { config, ... }:
    let
      exporters = config.services.prometheus.exporters;
    in
    {
      services.prometheus.exporters = {
        node = {
          enable = true;
          # drm: amdgpu busy %, VRAM/GTT use. hwmon (temperatures) is on by default.
          enabledCollectors = [ "drm" ];
        };
        systemd.enable = true;
      };

      networking.firewall.interfaces.tailscale0.allowedTCPPorts = [
        exporters.node.port
        exporters.systemd.port
      ];
    };
}
