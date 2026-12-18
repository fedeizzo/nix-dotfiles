{ inputs, ... }:

{
  flake-file.inputs.nix-topology.url = "github:oddlama/nix-topology";

  imports = [
    inputs.nix-topology.flakeModule
  ];

  perSystem = { config, pkgs, ... }: {
    topology = {
      modules = [
        (
          { config, ... }:
          let
            inherit (config.lib.topology)
              mkConnection
              mkInternet
              mkRouter
              ;
          in
          {
            # The services overview repeats every service already listed on homelab's card.
            renderers.elk.overviews.services.enable = false;

            nodes = {
              internet = mkInternet {
                connections = mkConnection "router" "wan1";
              };

              router = mkRouter "Router" {
                interfaceGroups = [
                  [ "eth1" "wifi" ]
                  [ "wan1" ]
                ];
                interfaces = {
                  eth1 = {
                    network = "home";
                    addresses = [ "192.168.1.254/24" ];
                  };
                  wifi = {
                    network = "home";
                    addresses = [ "192.168.1.254/24" ];
                  };
                };
                connections.eth1 = mkConnection "homelab" "eth0";
                connections.wifi = mkConnection "oven" "wlp0s20f3";
              };
            };

            networks = {
              home = {
                name = "Home";
                cidrv4 = "192.168.1.0/24";
              };
              tailnet = {
                name = "Headscale tailnet";
                cidrv4 = "100.64.0.0/10";
              };
            };
          }
        )
      ];
    };
  };
}
