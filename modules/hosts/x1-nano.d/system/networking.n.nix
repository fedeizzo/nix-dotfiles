{
  flake.modules.nixos.x1-nano = {
    networking = {
      networkmanager = {
        dns = "none";
        wifi.powersave = true;
      };
      dhcpcd.enable = false;
      # blocky on homelab over the tailnet, public fallback when it's unreachable.
      nameservers = [ "100.64.0.5" "1.1.1.1" ];
      firewall = {
        enable = true;
        allowedTCPPorts = [ 2300 ];
      };
      interfaces.wlp0s20f3 = { };
    };
  };
}
