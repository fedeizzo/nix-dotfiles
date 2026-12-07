# Headscale: self-hosted Tailscale control server for the personal tailnet.
# Exposed through Traefik at headscale.fedeizzo.dev, login through Authentik OIDC.
# Migration plan: plan.md at the repo root.
{
  flake.modules.nixos.headscale = { config, lib, pkgs, ... }:
    let
      port = 8070; # 8080 is taken by the Traefik dashboard
      dataDir = "/var/lib/headscale";

      # Authentik username of the owner, as Headscale sees it after the OIDC login.
      owner = "fedeizzo@";
      # Authentik group of the owner (admin); its members may log in to Headscale.
      ownerAuthentikGroup = "homelab";

      # Tailnet groups for other people, keyed by their Authentik group name (members of that
      # group may log in to Headscale). Headscale doesn't read OIDC groups, so the members are
      # listed here too, by Authentik username. Services join a group with fi.services.groups.
      #   media = [ "alice" "bob" ];
      # Revoking someone: allowed_groups is only checked at login, so removing them from the
      # Authentik group is not enough. Remove them here (deploy) AND delete their nodes on
      # homelab: `headscale nodes list --user <name>`, `headscale nodes delete -i <id>`.
      tailnetGroups = { };

      # Non-exposed services behind Traefik: reachable over the tailnet entrypoint, each guarded
      # by tailnet-authz (traefik.n.nix), which reads the capability granted below.
      tailnetServices = builtins.filter (s: s.shouldBehindReverseProxy && !s.isExposed) config.fi.services;
      servicesOf = group: map (s: s.name) (builtins.filter (s: builtins.elem group s.groups) tailnetServices);
      svcCap = config.fi.tailnetAuthz.capability;

      # Access to homelab's Traefik (tailnet entrypoint) plus the list of services allowed there.
      serviceGrants = src: svcs: lib.optionals (svcs != [ ]) [
        { inherit src; dst = [ "tag:homelab" ]; ip = [ "tcp:443" ]; }
        { inherit src; dst = [ "tag:homelab" ]; app.${svcCap} = [ { svc = svcs; } ]; }
      ];

      # Default deny: only the grants below are allowed.
      # Tags: every server has tag:server; homelab also has tag:homelab.
      policy = {
        # No owners: a device can't claim a tag by itself (e.g. `tailscale up
        # --advertise-tags=tag:homelab` to reach the auth-less services). Tags are only set by
        # the admin on homelab with `headscale nodes tag`.
        tagOwners = {
          "tag:server" = [ ];
          "tag:homelab" = [ ];
        };
        groups = lib.mapAttrs' (g: members: lib.nameValuePair "group:${g}" (map (u: "${u}@") members)) tailnetGroups;
        grants = [
          # Owner devices among themselves.
          { src = [ owner ]; dst = [ owner ]; ip = [ "*" ]; }
          # Owner devices to the servers: SSH.
          { src = [ owner ]; dst = [ "tag:server" ]; ip = [ "tcp:22" ]; }
          # homelab to the other servers: llama-swap peers, collie, restic (all without auth).
          { src = [ "tag:homelab" ]; dst = [ "tag:server" ]; ip = [ "*" ]; }
          # Shared nix cache (harmonia) between all servers.
          { src = [ "tag:server" ]; dst = [ "tag:server" ]; ip = [ "tcp:5000" ]; }
        ]
        # Owner: every tailnet service. Groups: only the services listing them.
        ++ serviceGrants [ owner ] (map (s: s.name) tailnetServices)
        ++ lib.concatLists (lib.mapAttrsToList (g: _: serviceGrants [ "group:${g}" ] (servicesOf g)) tailnetGroups);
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

          # MagicDNS names (<host>.ts.fedeizzo.dev) are for server-to-server links, which follow
          # each node's current tailnet IP. Only servers accept tailnet DNS (tailscale-server
          # module); clients keep `--accept-dns=false`. Internal service names stay in public DNS
          # (dns-updater).
          dns = {
            magic_dns = true;
            base_domain = "ts.fedeizzo.dev";
            override_local_dns = false;
          };

          oidc = {
            issuer = "https://auth.fedeizzo.dev/application/o/headscale/";
            # client_id comes from HEADSCALE_OIDC_CLIENT_ID (see the sops template below).
            client_secret_path = config.sops.secrets.headscale-oidc-client-secret.path;
            pkce.enabled = true;
            # Second check after the Authentik application binding: only these Authentik groups.
            allowed_groups = [ ownerAuthentikGroup ] ++ lib.attrNames tailnetGroups;
          };

          policy = {
            mode = "file";
            path = pkgs.writeText "headscale-policy.json" (builtins.toJSON policy);
          };

          # No client logs shipped to Tailscale's log service.
          logtail.enabled = false;
        };
      };

      assertions = [
        {
          assertion = lib.all (s: lib.all (g: builtins.hasAttr g tailnetGroups) s.groups) config.fi.services;
          message = "headscale: fi.services.groups references groups missing from tailnetGroups";
        }
        {
          # Only non-exposed services are served on the tailnet entrypoint; groups elsewhere do nothing.
          assertion = lib.all (s: s.groups == [ ] || (s.shouldBehindReverseProxy && !s.isExposed)) config.fi.services;
          message = "headscale: fi.services.groups set on a service that isn't served on the tailnet entrypoint";
        }
      ];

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
          restartUnits = [ "headscale.service" ];
        };
        headscale-oidc-client-id = {
          sopsFile = ./headscale-homelab-secrets.yaml;
          key = "oidc-client-id";
          restartUnits = [ "headscale.service" ];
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
          ${pkgs.curl}/bin/curl -fsS -o /dev/null --connect-timeout 3 --max-time 5 \
            --retry 12 --retry-delay 2 --retry-all-errors \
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
