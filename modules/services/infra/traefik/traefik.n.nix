{
  flake.modules.nixos.traefik = { config, lib, pkgs, inputs, ... }:
    let

      authHandlers = {
        proxy = [ "authentik" ];
        none = [ ];
      };

      stripPrefixName = service: "${service.name}-strip-prefix";

      routersGenerator = services: builtins.listToAttrs
        (map
          (service:
            let
              hostRule = lib.concatMapStringsSep " || " (h: "Host(`${h}`)") service.hosts;
            in
            {
              inherit (service) name;
              value = {
                entryPoints = [ (if service.isExposed then "websecure" else "wgsecure") ];
                # trailing slash so a prefix like /git does not also match /github/...
                rule = if service.pathPrefix == null then hostRule else "(${hostRule}) && PathPrefix(`${service.pathPrefix}/`)";
                service = service.name;
                priority = 10;
                # middlewares = lib.lists.optional (service.subdomain != "auth") "authentik";
                middlewares = authHandlers."${service.authType}"
                  ++ lib.optional (service.pathPrefix != null) (stripPrefixName service);
              };
            }
          )
          services);

      stripPrefixMiddlewaresGenerator = services: builtins.listToAttrs
        (map
          (service: {
            name = stripPrefixName service;
            value.stripPrefix.prefixes = [ service.pathPrefix ];
          })
          (builtins.filter (service: service.pathPrefix != null) services));

      servicesGenerator = services: builtins.listToAttrs
        (map
          (service:
            {
              inherit (service) name;
              value = {
                loadBalancer = {
                  servers = [
                    { url = "http://${service.host}:${toString service.port}${service.path}"; }
                  ];
                };
              };
            }
          )
          services);

      # extraHosts are outside the fedeizzo.dev authForwarder, so proxy-auth ones need their own outpost route
      outpostRoutersGenerator = services: builtins.listToAttrs (map
        (service: {
          name = "${service.name}-outpost";
          value = {
            entryPoints = [ (if service.isExposed then "websecure" else "wgsecure") ];
            rule = "(${lib.concatMapStringsSep " || " (h: "Host(`${h}`)") service.extraHosts}) && PathPrefix(`/outpost.goauthentik.io/`)";
            service = "authentik";
            priority = 150;
          };
        })
        (builtins.filter (service: service.authType == "proxy" && service.extraHosts != [ ]) services));

      # ── Tailnet entrypoint ────────────────────────────────────────────────────
      # Every non-exposed service also gets a router on the `tailnet` entrypoint (homelab's
      # tailnet IP), guarded by its own tailnet-authz check with the service name fixed in the
      # URL: the checker never parses the Host header. Who may use what is decided by the
      # Headscale grants (headscale.n.nix), generated from fi.services.
      tailnetAuthzName = service: "tailnet-authz-${service.name}";

      tailnetAuthzMiddlewaresGenerator = services: builtins.listToAttrs (map
        (service: {
          name = tailnetAuthzName service;
          value.forwardAuth.address =
            "http://127.0.0.1:${toString config.fi.tailnetAuthz.port}/check?svc=${service.name}";
        })
        services);

      tailnetRoutersGenerator = services: lib.mapAttrs'
        (name: router: lib.nameValuePair "${name}-tailnet" (router // {
          entryPoints = [ "tailnet" ];
          middlewares = [ (tailnetAuthzName (lib.findFirst (s: s.name == name) null services)) ] ++ router.middlewares;
        }))
        (routersGenerator services);

      # Authentik forward-auth callback (/outpost.goauthentik.io/) on the tailnet entrypoint: the
      # websecure-only authForwarder doesn't cover it. One per proxy-auth service, behind that
      # service's own check.
      tailnetOutpostRoutersGenerator = services: builtins.listToAttrs (map
        (service: lib.nameValuePair "${service.name}-outpost-tailnet" {
          entryPoints = [ "tailnet" ];
          rule = "(${lib.concatMapStringsSep " || " (h: "Host(`${h}`)") service.hosts}) && PathPrefix(`/outpost.goauthentik.io/`)";
          service = "authentik";
          priority = 150;
          middlewares = [ (tailnetAuthzName service) ];
        })
        (builtins.filter (service: service.authType == "proxy") services));

      reverseProxiedServices = builtins.filter (service: service.shouldBehindReverseProxy) config.fi.services;

      groupedServices = builtins.groupBy (service: toString service.isExposed) reverseProxiedServices;

      exposedServices = groupedServices."1" or [ ];
      notExposedServices = groupedServices."" or [ ];

      # dns-updater only manages the fedeizzo.dev zone
      # unique: services sharing a host through pathPrefix need a single record
      defaultHosts = services: lib.concatStringsSep " " (lib.unique (map (s: s.defaultHost) (builtins.filter (s: s.useDefaultDomain) services)));
      exposedDomains = defaultHosts exposedServices;
      notExposedDomains = defaultHosts notExposedServices;

      dns-updater = pkgs.buildGoModule {
        pname = "dns-updater";
        version = "1.0.0";
        src = ./dns-updater;
        vendorHash = "sha256-rpg1fAC7KH5jtAO28iNsyADnZ1H1teKlg7CHVaGLUvk=";
        meta.mainProgram = "dns-updater";
      };
    in {
      imports = [ inputs.self.modules.nixos.tailnet-authz ];

      environment.systemPackages = [ dns-updater ];

      systemd.services.dns-updater = {
        enable = true;
        description = "dns-updater";
        wantedBy = [ "multi-user.target" ];
        after = [ "network.target" ];
        serviceConfig = {
          User = "dns-updater";
          Group = "keys";
          DynamicUser = true;
          RuntimeDirectoryMode = "0400";
          Type = "oneshot";
          ExecStart = "${lib.getExe dns-updater} -token-path '${config.sops.secrets.dns-updater-password.path}' -zone-id-path '${config.sops.secrets.dns-updater-zone-id.path}' -exposed '${exposedDomains}' -internal '${notExposedDomains}'";
          StateDirectory = "dns-updater";
        };
      };

      systemd.timers.dns-updater = {
        enable = false;
        description = "Run dns-updater";
        wantedBy = [ "timers.target" ];
        timerConfig = {
          OnBootSec = "1h";
          OnUnitInactiveSec = "1h";
        };
      };

      sops.secrets.dns-updater-password = {
        format = "yaml";
        mode = "0440";
        group = "keys";
        sopsFile = ./traefik-homelab-secrets.yaml;
      };
      sops.secrets.dns-updater-zone-id = {
        format = "yaml";
        mode = "0440";
        group = "keys";
        sopsFile = ./traefik-homelab-secrets.yaml;
      };

      services.whoami = {
        enable = true;
        port = 15558;
      };
    services.traefik = {
      enable = true;
      dataDir = "/var/volumes/traefik";
      group = "traefik";
      environmentFiles = [ "/var/container_envs/traefik" ];
      staticConfigOptions = {
        global = { checkNewVersion = false; sendAnonymousUsage = false; };
        metrics = {
          prometheus = { addRoutersLabels = true; addServicesLabels = true; entryPoint = "metrics"; };
        };
        serversTransport = { insecureSkipVerify = true; };
        api = { insecure = true; dashboard = true; debug = false; };
        log = { level = "INFO"; filePath = "/var/volumes/traefik/log/traefik.json"; format = "json"; };
        accessLog = {
          filePath = "/var/volumes/traefik/log/access.json";
          format = "json";
          bufferingSize = 0; # collect logs as in-memory buffer before writing into log file
          fields = {
            headers = {
              defaultMode = "drop"; # drop all headers per default
              names = {
                User-Agent = "keep"; # log user agent strings
              };
            };
          };
        };
        entryPoints = {
          metrics = {
            address = ":8082";
          };
          web = {
            address = "192.168.1.65:80"; # allow only ethernet interface
            http = {
              redirections = {
                entrypoint = { to = "websecure"; };
              };
            };
          };
          websecure = {
            address = "192.168.1.65:443"; # allow only ethernet interface
            http = {
              tls = {
                certResolver = "leresolver";
                domains = [
                  { main = "fedeizzo.dev"; sans = [ "*.fedeizzo.dev" ]; }
                  { main = "gufo.blog"; sans = [ "*.gufo.blog" ]; } # apex stays on github pages, cert only
                ];
              };
              middlewares = [ "secHeaders@file" ];
            };
          };
          wgsecure = {
            address = "192.168.7.1:443"; # allow only wireguard interface
            http = {
              tls = {
                certResolver = "leresolver";
                domains = [
                  { main = "fedeizzo.dev"; sans = [ "*.fedeizzo.dev" ]; }
                ];
              };
              middlewares = [ "secHeaders@file" ];
            };
          };
          # Tailnet clients: 443 arriving on tailscale0 is redirected here (nat PREROUTING, keeps
          # the client source IP). 8443 itself is refused on every other interface. No dependency
          # on homelab's tailnet IP, so Traefik never fails to bind when tailscale is down.
          tailnet = {
            address = ":8443";
            # No forwardedHeaders.trustedIPs: Traefik overwrites X-Forwarded-For with the real
            # peer, which tailnet-authz relies on.
            http = {
              tls = {
                certResolver = "leresolver";
                domains = [
                  { main = "fedeizzo.dev"; sans = [ "*.fedeizzo.dev" ]; }
                ];
              };
              middlewares = [ "secHeaders@file" ];
            };
          };
          # localhostonly = {
          #   address = "127.0.0.1:34486"; # allow only localhost to reach this entrypoint
          #   http = {
          #     tls = {
          #       certResolver = "leresolver";
          #       domains = [
          #         { main = "fedeizzo.dev"; sans = [ "*.fedeizzo.dev" ]; }
          #       ];
          #     };
          #     middlewares = [ "secHeaders@file" ];
          #   };
          # };
        };
        certificatesResolvers =
          {
            leresolver = {
              acme = {
                email = "letsencrypt.alert@fedeizzo.dev";
                storage = "/var/volumes/traefik/acme.json";
                dnsChallenge = {
                  provider = "cloudflare";
                  delaybeforecheck = "0s";
                  resolvers = [ "1.1.1.1:53" "8.8.8.8:53" ];
                };
              };
            };
          };
      };

      dynamicConfigOptions = {
        http = {
          middlewares = {
            secHeaders = {
              headers = {
                browserXssFilter = true; # enables basic protection against reflected XSS
                contentTypeNosniff = true; # tells browsers not to try to guess the content type
                frameDeny = true; # prevent clickjacking
                customFrameOptionsValue = "SAMEORIGIN"; # prevent clickjacking
                stsIncludeSubdomains = true; # enforce strict HTTPS
                stsPreload = true; # enforce strict HTTPS
                stsSeconds = 31536000; # enforce strict HTTPS
                customResponseHeaders = { server = ""; x-powered-by = ""; }; # remove some unnecessary info from the header
              };
            };
            # wake-on-lan = {
            #   forwardAuth = {
            #     address = "http://127.0.0.1:35867/wake";
            #     trustForwardHeader = true;
            #     authResponseHeaders = [
            #       "X-Wake-On-Lan"
            #     ];
            #   };
            # };
            authentik = {
              forwardAuth = {
                address = "http://localhost:9000/outpost.goauthentik.io/auth/traefik";
                trustForwardHeader = true;
                authResponseHeaders = [
                  "X-authentik-username"
                  "X-authentik-groups"
                  "X-authentik-entitlements"
                  "X-authentik-email"
                  "X-authentik-name"
                  "X-authentik-uid"
                  "X-authentik-jwt"
                  "X-authentik-meta-jwks"
                  "X-authentik-meta-outpost"
                  "X-authentik-meta-provider"
                  "X-authentik-meta-app"
                  "X-authentik-meta-version"
                ];
              };
            };
          } // stripPrefixMiddlewaresGenerator reverseProxiedServices
          // tailnetAuthzMiddlewaresGenerator notExposedServices;
          routers = {
            authForwarder = {
              entryPoints = [ "websecure" ];
              rule = "HostRegexp(`{subdomain:[a-z0-9]+}.fedeizzo.dev`) && PathPrefix(`/outpost.goauthentik.io/`)";
              service = "authentik";
              priority = 150;
            };
            llm-provider = {
              rule = "Host(`llm.fedeizzo.dev`)";
              entryPoints = [ "wgsecure" ];
              service = "llm-provider";
              middlewares = [ ];
            };
          } // (routersGenerator reverseProxiedServices)
          // (outpostRoutersGenerator reverseProxiedServices)
          // (tailnetRoutersGenerator notExposedServices)
          // (tailnetOutpostRoutersGenerator notExposedServices);
          services = {
            llm-provider = {
              loadBalancer = { servers = [{ url = "http://192.168.1.67:9999"; }]; };
            };
          } // servicesGenerator reverseProxiedServices;
        };
      };
    };

    systemd.services.traefik = {
      serviceConfig = {
        SupplementaryGroups = [ "nextcloud" ];
        RestartSec = "2s";
      };
      # Upstream: 5 starts per 24h, after which Traefik stays down for a day.
      startLimitIntervalSec = lib.mkForce 300;
      startLimitBurst = lib.mkForce 10;
    };

    # Tailnet entrypoint: redirect 443 → 8443 only for traffic arriving on tailscale0, and refuse
    # 8443 from any other interface (lo, eth0, wg0, ...). Inserted first in nixos-fw, ahead of
    # trustedInterfaces. Untagged tailnet clients without a grant never reach 443 (Headscale ACL);
    # the rest are checked per service by tailnet-authz.
    networking.firewall = {
      interfaces.tailscale0.allowedTCPPorts = [ 8443 ];
      # Redirect is IPv4 only: internal names are published as A records (dns-updater).
      extraCommands = ''
        iptables -t nat -D PREROUTING -i tailscale0 -p tcp --dport 443 -j REDIRECT --to-ports 8443 2>/dev/null || true
        iptables -t nat -I PREROUTING 1 -i tailscale0 -p tcp --dport 443 -j REDIRECT --to-ports 8443
        iptables -I nixos-fw 1 -p tcp --dport 8443 ! -i tailscale0 -j nixos-fw-refuse
        ip6tables -I nixos-fw 1 -p tcp --dport 8443 ! -i tailscale0 -j nixos-fw-refuse
      '';
      extraStopCommands = ''
        iptables -t nat -D PREROUTING -i tailscale0 -p tcp --dport 443 -j REDIRECT --to-ports 8443 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 8443 ! -i tailscale0 -j nixos-fw-refuse 2>/dev/null || true
        ip6tables -D nixos-fw -p tcp --dport 8443 ! -i tailscale0 -j nixos-fw-refuse 2>/dev/null || true
      '';
    };

    assertions =
      let
        routers = config.services.traefik.dynamicConfigOptions.http.routers;
        tailnetNames = map (s: s.name) notExposedServices;
        # A router without entryPoints would attach to every entrypoint, tailnet included.
        noEntryPoints = lib.attrNames (lib.filterAttrs (_: r: (r.entryPoints or [ ]) == [ ]) routers);
        # Each tailnet router must carry the check of its own service: <svc>-tailnet or
        # <svc>-outpost-tailnet → tailnet-authz-<svc>.
        routerSvc = name: lib.removeSuffix "-outpost" (lib.removeSuffix "-tailnet" name);
        unguarded = lib.attrNames (lib.filterAttrs
          (name: r: builtins.elem "tailnet" (r.entryPoints or [ ]) && !(
            lib.hasSuffix "-tailnet" name
            && builtins.elem (routerSvc name) tailnetNames
            && builtins.elem "tailnet-authz-${routerSvc name}" (r.middlewares or [ ])
          ))
          routers);
        badNames = builtins.filter
          (n: builtins.match "[a-z0-9][a-z0-9-]{0,62}" n == null
            || lib.hasSuffix "-tailnet" n || lib.hasSuffix "-outpost" n)
          tailnetNames;
      in
      [
        {
          assertion = noEntryPoints == [ ];
          message = "traefik: routers without explicit entryPoints (they would also attach to the tailnet entrypoint): ${toString noEntryPoints}";
        }
        {
          assertion = unguarded == [ ];
          message = "traefik: tailnet routers without their own tailnet-authz check: ${toString unguarded}";
        }
        {
          assertion = badNames == [ ];
          message = "traefik: service names unusable as tailnet-authz svc or clashing with generated router names: ${toString badNames}";
        }
      ];

    users.users.traefik = {
      uid = 990;
      isSystemUser = true;
      group = "traefik";
    };
    users.groups.traefik.gid = 990;
  };
}
