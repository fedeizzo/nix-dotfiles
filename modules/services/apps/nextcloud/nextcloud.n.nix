{
  flake.modules.nixos.nextcloud = { config, lib, pkgs, pkgs-unstable, ... }:
    let
      # Must match the app store's notify_push app, which `occ upgrade` updates: the setup
      # service fails on a mismatch. nixos-26.11 is still at 1.4.1; use pkgs.nextcloud-notify_push
      # again once it has 1.5.1. Same source, hashes and features as nixpkgs' 1.5.1.
      notify_push = pkgs.nextcloud-notify_push.overrideAttrs (finalAttrs: old: {
        version = "1.5.1";
        src = pkgs.fetchFromGitHub {
          owner = "nextcloud";
          repo = "notify_push";
          tag = "v${finalAttrs.version}";
          hash = "sha256-Cso6iCwwkH0lvQyFB56MnNE98Tke+xwvcKkiLE/bOdk=";
        };
        cargoDeps = pkgs.rustPlatform.fetchCargoVendor {
          inherit (finalAttrs) src;
          name = "notify_push-${finalAttrs.version}-vendor";
          hash = "sha256-3L5x7FHxkSVojDU/6MouHIDxDki+0Kul1xlxdLpT+SE=";
        };
        nativeCheckInputs = (old.nativeCheckInputs or [ ]) ++ [ pkgs.cacert ];
        cargoBuildNoDefaultFeatures = true;
        cargoBuildFeatures = [ "systemd" ];
        cargoCheckNoDefaultFeatures = true;
        cargoCheckFeatures = [ "systemd" ];
      });
    in
    {
      # users.users.nextcloud.extraGroups = lib.mkIf config.services.nextcloud.enable [ "render" "users" "keys" ];
      services = {
        nginx.virtualHosts."nextcloud.fedeizzo.dev".listen = [{ addr = "127.0.0.1"; port = 8180; }];
        nginx.recommendedProxySettings = true;

        nextcloud = {
          enable = true;
          package = pkgs.nextcloud35;
          home = "/var/lib/nextcloud";

          hostName = "nextcloud.fedeizzo.dev";
          https = true;
          config = {
            dbtype = "pgsql";
            dbhost = "localhost:5432";
            dbname = "nextcloud";
            dbuser = "nextcloud";
            dbpassFile = config.sops.secrets.nextcloud-pg-password.path;
          };
          settings = {
            overwriteprotocol = "https";
            trusted_proxies = [ "127.0.0.1" "::1" ]; # Trust Traefik (localhost)
            maintenance_window_start = "1"; # run intensive task between 1AM and 5AM
            default_phone_region = "FR";
            log_type = "file";
          };
          phpOptions = {
            "opcache.interned_strings_buffer" = "16";
            "opcache.memory_consumption" = "256";
            "realpath_cache_size" = "0";
            "opcache.jit" = "1255";
            "opcache.jit_buffer_size" = "8M";
          };

          # push notification for nextcloud-client
          notify_push = {
            enable = true;
            package = notify_push;
            nextcloudUrl = "http://127.0.0.1:8180";
          };

          # cache
          caching = {
            redis = true;
          };
          configureRedis = true;


          # apps are installed and updated from the app store only (store-apps).
          # The notify_push module adds its app to extraApps, but `occ upgrade`
          # reinstalls the app store copy too and the two collide, so drop the
          # nix copy. Keep the store app version in line with the notify_push daemon
          # above (both 1.5.1).
          appstoreEnable = true;
          extraApps = lib.mkForce { };
          enableImagemagick = true;
          autoUpdateApps.enable = false;
        };

        collabora-online = {
          enable = true;
          # 26.05 flags libreoffice-collabora 25.04 as insecure: its LibreOffice
          # EOL check (versionOlder "26.2.7.3") also matches the collabora build
          package = pkgs-unstable.collabora-online;
          port = 9980; # default
          settings = {
            # Rely on reverse proxy for SSL
            ssl = {
              enable = false;
              termination = true;
            };

            # Listen on loopback interface only, and accept requests from ::1
            net = {
              listen = "loopback";
              post_allow.host = [ "::1" ];
            };

            # Restrict loading documents from WOPI Host nextcloud.fedeizzo.dev
            storage.wopi = {
              "@allow" = true;
              host = [ "nextcloud.fedeizzo.dev" ];
            };

            # Set FQDN of server
            server_name = "collabora.fedeizzo.dev";
          };
        };
      };

      # sometimes nextcloud starts before pg
      systemd.services.nextcloud-update-db = {
        after = lib.mkAfter [ "postgresql.service" ];
      };

      systemd.services.nextcloud-setup = {
        after = lib.mkAfter [ "postgresql.service" ];
      };

      fi.services = [
        {
          name = "nextcloud";
          port = 8180;
          isExposed = false;
          dashboardSection = "Exposed media";
          toPersist = [
            {
              directory = config.services.nextcloud.datadir;
              user = "nextcloud";
              group = "nextcloud";
              mode = "u=rwx,g=rx,o=";
            }
          ];
          toBackup = [
            "/persist${config.services.nextcloud.datadir}"
          ];
        }
        {
          name = "collabora"; inherit (config.services.collabora-online) port; isExposed = true;
          dashboardSection = "Exposed media";
          dashboardIcon = "collabora-online";
        }
      ];

      users.users.nextcloud = {
        uid = 975;
        group = "nextcloud";
      };
      users.groups.nextcloud.gid = 969;
    };

  flake.modules.homeManager.nextcloud = { pkgs, pkgs-unstable, ... }: {
    services.nextcloud-client = {
      enable = true;
      # nixos-26.11 (c8885d2) fails to build nextcloud-client against Qt 6.12.1, so nothing is
      # cached; the fix (nixpkgs 8cc393f) is not in the channel yet. Back to pkgs once it is.
      package = pkgs-unstable.nextcloud-client;
      startInBackground = true;
    };
    home.packages = [ pkgs.libreoffice ];
  };
}
