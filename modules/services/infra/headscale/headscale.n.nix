# Headscale: self-hosted Tailscale control server for the personal tailnet.
# Exposed through Traefik at headscale.fedeizzo.dev, login through Authentik OIDC.
# Migration plan: plan.md at the repo root.
{
  flake.modules.nixos.headscale = { config, pkgs, ... }:
    let
      port = 8070; # 8080 is taken by the Traefik dashboard
      dataDir = "/var/lib/headscale";

      # Authentik username of the owner, as Headscale sees it after the OIDC login.
      owner = "fedeizzo@";

      # Default deny: only the rules below are allowed.
      policy = {
        tagOwners."tag:server" = [ owner ];
        acls = [
          { action = "accept"; src = [ owner ]; dst = [ "*:*" ]; }
          { action = "accept"; src = [ "tag:server" ]; dst = [ "tag:server:*" ]; }
        ];
      };
    in
    {
      services.headscale = {
        enable = true;
        address = "127.0.0.1";
        inherit port;
        settings = {
          server_url = "https://headscale.fedeizzo.dev";
          # Admin API and metrics stay on localhost.
          grpc_listen_addr = "127.0.0.1:50443";
          grpc_allow_insecure = false;
          metrics_listen_addr = "127.0.0.1:9095";

          # Internal names stay in public DNS (dns-updater); no MagicDNS on clients.
          dns = {
            magic_dns = false;
            override_local_dns = false;
          };

          oidc = {
            issuer = "https://auth.fedeizzo.dev/application/o/headscale/";
            # client_id comes from HEADSCALE_OIDC_CLIENT_ID (see the sops template below).
            client_secret_path = config.sops.secrets.headscale-oidc-client-secret.path;
            pkce.enabled = true;
          };

          policy = {
            mode = "file";
            path = pkgs.writeText "headscale-policy.json" (builtins.toJSON policy);
          };

          # No client logs shipped to Tailscale's log service.
          logtail.enabled = false;
        };
      };

      # Public surface: only what clients need. The REST admin API (/api) and its docs (/swagger)
      # are answered 403 by Traefik; the local `headscale` CLI uses the unix socket instead.
      services.traefik.dynamicConfigOptions.http = {
        middlewares = {
          headscale-ratelimit.rateLimit = {
            average = 20;
            burst = 50;
            period = "1s";
          };
          headscale-deny.ipAllowList.sourceRange = [ "127.0.0.1/32" ];
        };
        routers = {
          # Appended to the router generated from fi.services below.
          headscale.middlewares = [ "headscale-ratelimit" ];
          headscale-admin-api = {
            entryPoints = [ "websecure" ];
            rule = "Host(`headscale.fedeizzo.dev`) && (PathPrefix(`/api`) || PathPrefix(`/swagger`))";
            service = "headscale";
            middlewares = [ "headscale-deny" ];
            priority = 100;
          };
        };
      };

      sops.secrets = {
        headscale-oidc-client-secret = {
          sopsFile = ./headscale-homelab-secrets.yaml;
          key = "oidc-client-secret";
          owner = config.services.headscale.user;
        };
        headscale-oidc-client-id = {
          sopsFile = ./headscale-homelab-secrets.yaml;
          key = "oidc-client-id";
        };
      };

      # Headscale has no client_id_path; it reads HEADSCALE_<SECTION>_<KEY> overrides from the env.
      sops.templates."headscale.env".content = ''
        HEADSCALE_OIDC_CLIENT_ID=${config.sops.placeholder.headscale-oidc-client-id}
      '';
      systemd.services.headscale = {
        # OIDC discovery goes through Traefik and Authentik on this same host, and Headscale exits
        # at startup if it can't reach the issuer. Wait for it instead of failing the activation.
        after = [ "traefik.service" "authentik.service" ];
        wants = [ "traefik.service" "authentik.service" ];
        preStart = ''
          ${pkgs.curl}/bin/curl -fsS -o /dev/null --retry 30 --retry-delay 2 --retry-all-errors \
            ${config.services.headscale.settings.oidc.issuer}.well-known/openid-configuration
        '';
        serviceConfig = {
          # A list, so it merges with any other EnvironmentFile instead of conflicting.
          EnvironmentFile = [ config.sops.templates."headscale.env".path ];
          # On top of the upstream sandbox: no writable+executable memory (Go doesn't need it).
          MemoryDenyWriteExecute = true;
        };
      };

      environment.systemPackages = [ config.services.headscale.package ];

      fi.services = [
        {
          name = "headscale";
          inherit port;
          isExposed = true;
          dashboardSection = "Management";
          toPersist = [
            {
              directory = dataDir;
              user = config.services.headscale.user;
              group = config.services.headscale.group;
              mode = "u=rwx,g=,o=";
            }
          ];
          toBackup = [ "/persist${dataDir}" ];
        }
      ];
    };
}
