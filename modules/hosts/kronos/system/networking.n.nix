{
  # Wi-Fi only: the static address lives on a declarative NetworkManager profile.
  # The PSK comes from sops (wifi-kronos-secrets.env, `WIFI_PSK=...`) and is substituted
  # into the profile by NetworkManager-ensure-profiles at boot.
  flake.modules.nixos.kronos = { config, pkgs, ... }:
    let
      wifi = "wlp99s0";
    in
    {
      sops.secrets.wifi-env = {
        sopsFile = ./wifi-kronos-secrets.env;
        format = "dotenv";
      };

      # When association times out, NetworkManager asks for new secrets; with no secret
      # agent on a headless box that fails and blocks autoconnect for the profile until
      # someone brings it up by hand (2026-12-05: offline from 12:33 to 15:15 after a
      # reboot). Bring the profile back up whenever the interface isn't connected.
      systemd.services.wifi-watchdog = {
        description = "Reconnect ${wifi} when NetworkManager has given up";
        after = [ "NetworkManager.service" ];
        serviceConfig.Type = "oneshot";
        path = [ pkgs.networkmanager ];
        script = ''
          state=$(nmcli -g GENERAL.STATE device show ${wifi} || true)
          # Only act when idle-disconnected (30); leave connecting (40-90) and connected (100) alone.
          case "$state" in
            30*) echo "${wifi} state: $state, bringing microwave5 up"
                 nmcli connection up id microwave5 ifname ${wifi} || true ;;
          esac
        '';
      };
      systemd.timers.wifi-watchdog = {
        wantedBy = [ "timers.target" ];
        timerConfig = {
          OnBootSec = "3min";
          OnUnitActiveSec = "1min";
        };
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
                # Never stop retrying (the default gives up after 4 failures).
                autoconnect-retries = 0;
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
          # llama-swap and collie have no auth: open on the tailnet only, where the Headscale ACL lets
          # just tag:homelab (traefik, llama-swap peer) reach them.
          interfaces.tailscale0.allowedTCPPorts = [ config.services.llama-swap.port 8787 ];
        };
      };
    };
}
