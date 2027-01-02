{
  flake.modules.nixos.traefik = { config, lib, pkgs, inputs, ... }:
    let

      authHandlers = {
        proxy = [ "authentik" ];
        none = [ ];
      };

      stripPrefixName = service: "${service.name}-strip-prefix";

      # Non-exposed services: the tailnet entrypoint of their audience (tailnet-access.n.nix).
      tailnet = config.fi.tailnet;
      # Missing audience: placeholder, reported by the tailnet-access assertions.
      audienceEntryPoint = service: tailnet.entrypointOf.${tailnet.serviceIp.${service.name}} or "tailnet-missing-audience";
      entryPointsOf = service:
        if service.isExposed then [ "websecure" ] else [ (audienceEntryPoint service) ];
      ownerEntryPoint = tailnet.entrypointOf.${tailnet.audiences.""};

      routersGenerator = services: builtins.listToAttrs
        (map
          (service:
            let
              hostRule = lib.concatMapStringsSep " || " (h: "Host(`${h}`)") service.hosts;
            in
            {
              inherit (service) name;
              value = {
                entryPoints = entryPointsOf service;
                # trailing slash so a prefix like /git does not also match /github/...
                rule = if service.pathPrefix == null then hostRule else "(${hostRule}) && PathPrefix(`${service.pathPrefix}/`)";
                service = service.name;
                priority = 10;
                # middlewares = lib.lists.optional (service.subdomain != "auth") "authentik";
                middlewares = lib.optional (!service.allowFraming) "frameOptions"
                  ++ authHandlers."${service.authType}"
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
            entryPoints = entryPointsOf service;
            rule = "(${lib.concatMapStringsSep " || " (h: "Host(`${h}`)") service.extraHosts}) && PathPrefix(`/outpost.goauthentik.io/`)";
            service = "authentik";
            middlewares = [ "frameOptions" ];
            priority = 150;
          };
        })
        (builtins.filter (service: service.authType == "proxy" && service.extraHosts != [ ]) services));

      reverseProxiedServices = builtins.filter (service: service.shouldBehindReverseProxy) config.fi.services;

      groupedServices = builtins.groupBy (service: toString service.isExposed) reverseProxiedServices;

      exposedServices = groupedServices."1" or [ ];
      notExposedServices = groupedServices."" or [ ];

      # dns-updater only manages the fedeizzo.dev zone
      # unique: services sharing a host through pathPrefix need a single record
      defaultHosts = services: lib.concatStringsSep " " (lib.unique (map (s: s.defaultHost) (builtins.filter (s: s.useDefaultDomain) services)));
      exposedDomains = defaultHosts exposedServices;
      # internal names → their audience IP: "host=ip" pairs
      notExposedDomains = lib.concatStringsSep " " (lib.unique (map
        (s: "${s.defaultHost}=${config.fi.tailnet.serviceIp.${s.name}}")
        (builtins.filter (s: s.useDefaultDomain) notExposedServices))
        # hand-written routers on the owner audience
        ++ [ "traefik.fedeizzo.dev=${config.fi.tailnet.audiences.""}" ]);

      dns-updater = pkgs.buildGoModule {
        pname = "dns-updater";
        version = "1.0.0";
        src = ./dns-updater;
        vendorHash = "sha256-rpg1fAC7KH5jtAO28iNsyADnZ1H1teKlg7CHVaGLUvk=";
        meta.mainProgram = "dns-updater";
      };
    in {
      imports = [ inputs.self.modules.nixos.tailnet-access ];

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
        # Dashboard only through the `traefik-dashboard` router (owner audience + Authentik), not on
        # an open :8080 entrypoint.
        api = { insecure = false; dashboard = true; debug = false; };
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
        entryPoints = lib.mapAttrs' (ip: name: lib.nameValuePair name {
          # One per audience IP (tailnet-access.n.nix), on homelab's loopback.
          address = "${ip}:443";
          http = {
            tls = {
              certResolver = "leresolver";
              domains = [
                { main = "fedeizzo.dev"; sans = [ "*.fedeizzo.dev" ]; }
              ];
            };
            middlewares = [ "secHeaders@file" ];
          };
        }) config.fi.tailnet.entrypointOf // {
          metrics = {
            address = "127.0.0.1:8082"; # Prometheus scrapes locally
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
                stsIncludeSubdomains = true; # enforce strict HTTPS
                stsPreload = true; # enforce strict HTTPS
                stsSeconds = 31536000; # enforce strict HTTPS
                customResponseHeaders = { server = ""; x-powered-by = ""; }; # remove some unnecessary info from the header
              };
            };
            # Prevents clickjacking. Set per router, not in secHeaders: an entrypoint middleware sets
            # its headers last, so a router could not opt out (fi.services.*.allowFraming).
            frameOptions.headers.customFrameOptionsValue = "SAMEORIGIN";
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
          } // stripPrefixMiddlewaresGenerator reverseProxiedServices;
          routers = {
            authForwarder = {
              entryPoints = [ "websecure" ] ++ lib.attrValues config.fi.tailnet.entrypointOf;
              rule = "HostRegexp(`{subdomain:[a-z0-9]+}.fedeizzo.dev`) && PathPrefix(`/outpost.goauthentik.io/`)";
              service = "authentik";
              middlewares = [ "frameOptions" ];
              priority = 150;
            };
            traefik-dashboard = {
              rule = "Host(`traefik.fedeizzo.dev`)";
              entryPoints = [ ownerEntryPoint ];
              service = "api@internal";
              middlewares = [ "frameOptions" "authentik" ];
            };
            llm-provider = {
              rule = "Host(`llm.fedeizzo.dev`)";
              entryPoints = [ ownerEntryPoint ];
              service = "llm-provider";
              middlewares = [ "frameOptions" ];
            };
          } // (routersGenerator reverseProxiedServices)
          // (outpostRoutersGenerator reverseProxiedServices);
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

    assertions =
      let
        routers = config.services.traefik.dynamicConfigOptions.http.routers;
        # A router without entryPoints would attach to every entrypoint, tailnet ones included.
        noEntryPoints = lib.attrNames (lib.filterAttrs (_: r: (r.entryPoints or [ ]) == [ ]) routers);
        framingAllowed = map (s: s.name) (builtins.filter (s: s.allowFraming) reverseProxiedServices);
        noFrameOptions = lib.subtractLists framingAllowed
          (lib.attrNames (lib.filterAttrs (_: r: !(lib.elem "frameOptions" (r.middlewares or [ ]))) routers));
      in
      [{
        assertion = noEntryPoints == [ ];
        message = "traefik: routers without explicit entryPoints (they would attach to every entrypoint): ${toString noEntryPoints}";
      }
      {
        assertion = noFrameOptions == [ ];
        message = "traefik: routers without the frameOptions middleware (any site could embed them): ${toString noFrameOptions}";
      }];

    users.users.traefik = {
      uid = 990;
      isSystemUser = true;
      group = "traefik";
    };
    users.groups.traefik.gid = 990;
  };
}
