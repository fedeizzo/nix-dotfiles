# Headscale: self-hosted Tailscale control server for the personal tailnet.
# Exposed through Traefik at headscale.fedeizzo.dev, login through Authentik OIDC.
# Overview: docs/network.md.
{
  flake.modules.nixos.headscale = { config, lib, pkgs, pkgs-unstable, ... }:
    let
      port = 8070; # 8080 is taken by the Traefik dashboard
      dataDir = "/var/lib/headscale";

      # Authentik username of the owner, as Headscale sees it after the OIDC login.
      owner = "fedeizzo@";
      # Authentik group of the owner (admin); its members may log in to Headscale.
      ownerAuthentikGroup = "homelab";

      # Tailnet groups and audience IPs come from tailnet-access.n.nix (fi.tailnet).
      tailnet = config.fi.tailnet;
      # Audience IPs a group belongs to: those whose key lists it.
      audienceIpsOf = group: lib.mapAttrsToList (_: ip: "${ip}/32")
        (lib.filterAttrs (key: _: builtins.elem group (lib.splitString "+" key)) tailnet.audiences);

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
        groups = lib.mapAttrs' (g: members: lib.nameValuePair "group:${g}" (map (u: "${u}@") members)) tailnet.groups;
        # homelab's advertised audience subnet is approved without manual steps.
        autoApprovers.routes.${tailnet.prefix} = [ "tag:homelab" ];
        grants = [
          # Owner devices among themselves.
          { src = [ owner ]; dst = [ owner ]; ip = [ "*" ]; }
          # Owner devices to the servers: SSH.
          { src = [ owner ]; dst = [ "tag:server" ]; ip = [ "tcp:22" ]; }
          # Owner devices to blocky (DNS) on homelab.
          { src = [ owner ]; dst = [ "tag:homelab" ]; ip = [ "udp:53" "tcp:53" ]; }
          # homelab to the other servers: llama-swap peers, collie, restic (all without auth).
          { src = [ "tag:homelab" ]; dst = [ "tag:server" ]; ip = [ "*" ]; }
          # owner to the llama-swap UI on anvil (forge) and titan (kronos); no auth, so
          # owner only. homelab's llama-swap sits behind Traefik.
          {
            src = [ owner ];
            dst = map (h: "${config.fi.fleet.${h}.ipv4}/32") [ "forge" "kronos" ]
              ++ map (h: "${config.fi.fleet.${h}.ipv6}/128") [ "forge" "kronos" ];
            ip = [ "tcp:11435" ];
          }
          # Shared nix cache (harmonia) between all servers.
          { src = [ "tag:server" ]; dst = [ "tag:server" ]; ip = [ "tcp:5000" ]; }
          # Journals of every server to Loki on homelab (alloy.n.nix).
          { src = [ "tag:server" ]; dst = [ "tag:homelab" ]; ip = [ "tcp:3100" ]; }
          # SSH between all servers: mixer, anvil and titan reach each other (see ssh-key.n.nix).
          { src = [ "tag:server" ]; dst = [ "tag:server" ]; ip = [ "tcp:22" ]; }
          # perftest QP exchange from forge to homelab, the USB4-linked pair: QP setup goes
          # over the tailnet, the data over USB4 (see usb4-rdma.n.nix). The exchange is
          # unauthenticated, so only forge may dial it. homelab to forge (perftest, and the
          # gufo pair's rank 0 --tp-bind ports 29630-29632 on forge) is covered by the
          # tag:homelab rule above. forge's IPs from the fleet constants (modules/core/fleet.nix).
          { src = [ "${config.fi.fleet.forge.ipv4}/32" "${config.fi.fleet.forge.ipv6}/128" ]; dst = [ "tag:homelab" ]; ip = [ "tcp:18515" ]; }
        ]
        # Internal services (Traefik on the audience IPs): owner → every audience, each group →
        # the audiences it belongs to. Only tcp:443.
        ++ [{ src = [ owner ]; dst = map (ip: "${ip}/32") (lib.attrValues tailnet.audiences); ip = [ "tcp:443" ]; }]
        ++ lib.concatLists (lib.mapAttrsToList
          (g: _: lib.optional (audienceIpsOf g != [ ]) { src = [ "group:${g}" ]; dst = audienceIpsOf g; ip = [ "tcp:443" ]; })
          tailnet.groups);
      };
    in
    {
      services.headscale = {
        enable = true;
        # >= 0.29.8: earlier versions send each peer with the *viewer's* capability version, so a
        # Tailscale >= 1.106 client (hybrid post-quantum handshakes, capver 152) and older peers
        # never complete a WireGuard handshake (juanfont/headscale#3724).
        package = pkgs-unstable.headscale;
        address = "127.0.0.1";
        inherit port;
        settings = {
          server_url = "https://headscale.fedeizzo.dev";
          # Admin API and metrics stay on localhost.
          grpc_listen_addr = "127.0.0.1:50443";
          grpc_allow_insecure = false;
          metrics_listen_addr = "127.0.0.1:9095";

          # MagicDNS stays enabled in the tailnet, but no node accepts tailnet DNS
          # (`--accept-dns=false`): servers get <host>.ts.fedeizzo.dev from /etc/hosts
          # (networking.n.nix), internal service names come from public DNS (dns-updater).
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
            allowed_groups = [ ownerAuthentikGroup ] ++ lib.attrNames tailnet.groups;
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
            middlewares = [ "frameOptions" "headscale-deny" ];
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
