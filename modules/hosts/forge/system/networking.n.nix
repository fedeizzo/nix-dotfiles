{
  flake.modules.nixos.forge = { config, ... }: {
    networking = {
      defaultGateway = "192.168.1.254";
      nameservers = [ "1.1.1.1" ];
      interfaces.eno1 = {
        ipv4.addresses = [{
          address = "192.168.1.89";
          prefixLength = 24;
        }];
      };
      firewall = {
        enable = true;
        interfaces.eno1.allowedTCPPorts = [ 22 ];
        # llama-swap and collie have no auth: open on the tailnet only, where the Headscale ACL lets
        # just tag:homelab (traefik, llama-swap peer) reach them.
        interfaces.tailscale0.allowedTCPPorts = [ config.services.llama-swap.port 8787 ];
      };
    };
  };
}
