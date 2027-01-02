{
  flake.modules.nixos.streaming = { pkgs, config, lib, ... }: {
    environment.systemPackages = with pkgs; [
      jellyfin
      jellyfin-web
      jellyfin-ffmpeg
    ];

    services = {
      jellyfin = {
        enable = true;
        openFirewall = true;
        user = "media";
        group = "media";
      };
      seerr = {
        enable = true; # *rr integration in jellyfin
        # upstream preview-new-oidc tag, stable 3.2.0 has no OIDC
        # see https://github.com/seerr-team/seerr/discussions/2721
        package = pkgs.seerr.overrideAttrs (finalAttrs: prev:
          let
            src = pkgs.fetchFromGitHub {
              owner = "seerr-team";
              repo = "seerr";
              rev = "0aa680565233bcfd67bfa4bce5b12f9f89f134da"; # tag preview-new-oidc
              hash = "sha256-VZN6C02nVuF6tunTLQhDYF+nYS99jZlP/uywXRdkwZ4=";
            };
          in
          {
            version = "${prev.version}-preview-oidc";
            inherit src;
            pnpmDeps = prev.pnpmDeps.overrideAttrs {
              inherit src;
              outputHash = "sha256-gqjz0DM0VYdFKTkoKPG9fjAwZlKeQZS1GB4wwUcwZ9M=";
            };
          });
      };
      radarr = {
        enable = true; # movies
        user = "media";
        group = "media";
      };
      sonarr = {
        enable = true; # series
        user = "media";
        group = "media";
      };
      prowlarr.enable = true; # tracker
      bazarr = {
        enable = true; # subtitles
        user = "media";
        group = "media";
      };

      deluge = {
        enable = true;
        user = "media";
        group = "media";
        web.enable = true;
        dataDir = "/games/jellyfin/torrent";
      };
    };
    # Deluge reaches the internet only through NordVPN. NordVPN's SOCKS5 proxies refuse UDP
    # (trackers, DHT), so deluged runs in a network namespace whose only way out is a WireGuard
    # tunnel (NordLynx is WireGuard). If the tunnel is down, deluged has no network.
    sops.secrets.nordvpn-wg-private-key = {
      sopsFile = ./streaming-homelab-secrets.yaml;
      restartUnits = [ "deluge-vpn.service" ];
    };

    systemd.services.deluge-vpn = {
      description = "Network namespace with a NordVPN WireGuard tunnel for Deluge";
      after = [ "network.target" ];
      wantedBy = [ "multi-user.target" ];
      # restart, not stop + start: only a restart brings deluged back up as well
      stopIfChanged = false;
      path = [ pkgs.iproute2 pkgs.wireguard-tools ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      # nl1312.nordvpn.com. To pick another server (`station` and `public_key`):
      # https://api.nordvpn.com/v1/servers/recommendations?filters[servers_technologies][identifier]=wireguard_udp
      script = ''
        ip netns del deluge 2>/dev/null || true
        ip link del wg-deluge 2>/dev/null || true

        ip netns add deluge
        ip -n deluge link set lo up

        # Created in the host namespace, then moved: the encrypted packets keep using the host network.
        ip link add wg-deluge mtu 1420 type wireguard
        wg set wg-deluge \
          private-key ${config.sops.secrets.nordvpn-wg-private-key.path} \
          peer h6lOGo5QjV9zDnUYRPhrLb/RDluKcF+pMnNa29AI5DI= \
          endpoint 186.247.79.7:51820 \
          allowed-ips 0.0.0.0/0 \
          persistent-keepalive 25
        ip link set wg-deluge netns deluge
        ip -n deluge addr add 10.5.0.2/32 dev wg-deluge
        ip -n deluge link set wg-deluge up
        ip -n deluge route add default dev wg-deluge
      '';
      postStop = ''
        ip netns del deluge 2>/dev/null || true
        ip link del wg-deluge 2>/dev/null || true
      '';
    };

    systemd.services.deluged = {
      bindsTo = [ "deluge-vpn.service" ];
      after = [ "deluge-vpn.service" ];
      stopIfChanged = false; # restart also restarts delugeweb, which requires deluged
      serviceConfig = {
        NetworkNamespacePath = "/run/netns/deluge";
        # NordVPN's DNS, through the tunnel. Hiding /run removes the nscd socket: lookups through
        # it would be made by the host, outside the tunnel.
        BindReadOnlyPaths = [
          "${pkgs.writeText "deluge-resolv.conf" ''
            nameserver 103.86.96.100
            nameserver 103.86.99.100
          ''}:/etc/resolv.conf"
        ];
        TemporaryFileSystem = [ "/run" ];
      };
    };

    # delugeweb stays in the host namespace: forward its connection to the daemon's loopback.
    systemd.sockets.deluged-proxy = {
      wantedBy = [ "sockets.target" ];
      listenStreams = [ "127.0.0.1:58846" ];
    };
    systemd.services.deluged-proxy = {
      bindsTo = [ "deluge-vpn.service" ];
      after = [ "deluge-vpn.service" ];
      serviceConfig = {
        ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd 127.0.0.1:58846";
        NetworkNamespacePath = "/run/netns/deluge";
        DynamicUser = true;
      };
    };

    systemd.services.sonarr.serviceConfig.ProtectHome = lib.mkForce false;
    systemd.services.radarr.serviceConfig.ProtectHome = lib.mkForce false;
    # seerr's scheduler replays every missed run after a forward clock jump
    systemd.services.seerr = {
      wants = [ "time-sync.target" ];
      after = [ "time-sync.target" ];
    };

    nixpkgs.overlays = with pkgs; [
      (
        final: prev:
          {
            jellyfin-web = prev.jellyfin-web.overrideAttrs (finalAttrs: previousAttrs: {
              installPhase = ''
                runHook preInstall

                # this is the important line
                sed -i "s#</head>#<script src=\"configurationpage?name=skip-intro-button.js\"></script></head>#" dist/index.html

                mkdir -p $out/share
                cp -a dist $out/share/jellyfin-web

                runHook postInstall
              '';
            });
          }
      )
    ];

    virtualisation.oci-containers.containers."flaresolverr" = {
      image = "ghcr.io/flaresolverr/flaresolverr:latest";
      autoStart = true;
      ports = [ "8191:8191" ];

      environment = {
        LOG_LEVEL = "info";
      };
    };

    fi.services = [
      {
        name = "jellyfin";
        port = 8096;
        isExposed = true;
        allowFraming = true; # the LG webOS app loads the server in an iframe
        dashboardSection = "Exposed media";
        toPersist = [
          {
            directory = config.services.jellyfin.dataDir;
            user = "media";
            group = "media";
            mode = "u=rwx,g=,o=";
          }
        ];
        toBackup = [
          "/persist${config.services.jellyfin.dataDir}"
        ];
      }
      {
        name = "jellyseerr";
        port = 5055;
        isExposed = true;
        dashboardSection = "Exposed media";
        toPersist = [
          {
            directory = "/var/lib/private/seerr";
            user = "jellyseerr";
            group = "jellyseerr";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist/var/lib/private/seerr"
        ];
      }
      {
        name = "sonarr"; inherit (config.services.sonarr.settings.server) port; dashboardSection = "Media";
        toPersist = [
          {
            directory = config.services.sonarr.dataDir;
            user = "media";
            group = "media";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist${config.services.sonarr.dataDir}"
        ];
      }
      {
        name = "radarr"; inherit (config.services.radarr.settings.server) port; dashboardSection = "Media";
        toPersist = [
          {
            directory = config.services.radarr.dataDir;
            user = "media";
            group = "media";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist${config.services.radarr.dataDir}"
        ];
      }
      {
        name = "prowlarr"; inherit (config.services.prowlarr.settings.server) port; dashboardSection = "Media";
        toPersist = [
          {
            directory = "/var/lib/private/prowlarr";
            user = "prowlarr";
            group = "prowlarr";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist/var/lib/private/prowlarr"
        ];
      }
      {
        name = "deluge"; inherit (config.services.deluge.web) port; dashboardSection = "Media";
        toBackup = [
          "${config.services.deluge.dataDir}/.config"
        ];
      }
      {
        name = "bazarr";
        port = config.services.bazarr.settings.general.port;
        dashboardSection = "Media";
        toPersist = [
          {
            directory = "/var/lib/bazarr";
            user = "media";
            group = "media";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist/var/lib/bazarr"
        ];
      }
    ];

    # Consistent backup IDs across machines
    users.users = {
      media = {
        uid = 800;
        home = "/home/media";
        isSystemUser = true;
        group = "media";
      };
      prowlarr = {
        uid = 61654;
        group = "prowlarr";
        isSystemUser = true;
      };
      jellyseerr = {
        uid = 62900;
        group = "jellyseerr";
        isSystemUser = true;
      };
    };

    users.groups = {
      media.gid = 1800;
      prowlarr.gid = 61654;
      jellyseerr.gid = 62900;
    };
  };
}
