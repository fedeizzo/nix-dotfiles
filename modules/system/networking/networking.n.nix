{
  flake.modules.nixos.networking = { hostname, ... }: {
    networking = {
      hostName = hostname;
      networkmanager.enable = true;
      useDHCP = false;
      extraHosts = ''
        192.168.7.1 homelab
        192.168.1.89 forge
        192.168.1.90 kronos
      '';
    };
  };
}
