{
  flake.modules.nixos.networking = { hostname, ... }: {
    networking = {
      hostName = hostname;
      networkmanager.enable = true;
      useDHCP = false;
      # Servers by tailnet IP: works at home and away (deploy-rs, ssh). Stable while the node stays
      # registered in Headscale; after a re-registration update these (DISASTER_RECOVERY.md).
      extraHosts = ''
        100.64.0.5 homelab
        100.64.0.3 forge
        100.64.0.4 kronos
      '';
    };
  };
}
