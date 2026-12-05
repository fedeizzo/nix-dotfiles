{
  # Wi-Fi only: the static address lives on a declarative NetworkManager profile.
  # The PSK comes from sops (wifi-kronos-secrets.env, `WIFI_PSK=...`) and is substituted
  # into the profile by NetworkManager-ensure-profiles at boot.
  flake.modules.nixos.kronos = { config, ... }:
    let
      wifi = "wlp99s0";
    in
    {
      sops.secrets.wifi-env = {
        sopsFile = ./wifi-kronos-secrets.env;
        format = "dotenv";
      };

      networking = {
        networkmanager = {
          # Power saving adds latency and drops on a node that is always on.
          wifi.powersave = false;
          ensureProfiles = {
            environmentFiles = [ config.sops.secrets.wifi-env.path ];
            profiles.microwave5 = {
              connection = {
                id = "microwave5";
                type = "wifi";
                interface-name = wifi;
                autoconnect = true;
              };
              wifi = {
                mode = "infrastructure";
                ssid = "microwave5";
              };
              wifi-security = {
                key-mgmt = "wpa-psk";
                psk = "$WIFI_PSK";
              };
              ipv4 = {
                method = "manual";
                address1 = "192.168.1.90/24,192.168.1.254";
                dns = "1.1.1.1;";
              };
              ipv6.method = "auto";
            };
          };
        };

        firewall = {
          enable = true;
          interfaces.${wifi}.allowedTCPPorts = [ 22 ];
          # llama-swap and collie have no auth: only homelab (traefik, llama-swap peer) may reach them.
          extraCommands = ''
            iptables -A nixos-fw -p tcp -s 192.168.1.65 --dport ${toString config.services.llama-swap.port} -j nixos-fw-accept
            iptables -A nixos-fw -p tcp -s 192.168.1.65 --dport 8787 -j nixos-fw-accept
          '';
          extraStopCommands = ''
            iptables -D nixos-fw -p tcp -s 192.168.1.65 --dport ${toString config.services.llama-swap.port} -j nixos-fw-accept || true
            iptables -D nixos-fw -p tcp -s 192.168.1.65 --dport 8787 -j nixos-fw-accept || true
          '';
        };
      };
    };
}
