{
  # Generic `fi.mcp.servers` option: runs stdio MCP servers as hardened systemd
  # units, each wrapped by mcp-proxy so it is reachable over streamable HTTP
  # (`/mcp`) and SSE (`/sse`). Server definitions live in ./mcp.n.nix.
  # Endpoints are internal only for now; see ./TODO.md for the Authentik OAuth plan.
  flake.modules.nixos.fi-mcp = { config, lib, pkgs, ... }:
    let
      inherit (lib) mkOption types;
      cfg = config.fi.mcp;

      endpointModule = types.submodule {
        options = {
          address = mkOption {
            type = types.enum [ "127.0.0.1" "::1" ];
            description = "Loopback address of a host-local service the server may reach.";
          };
          port = mkOption { type = types.port; };
        };
      };

      serverModule = types.submodule {
        options = {
          package = mkOption {
            type = types.package;
            description = "Package providing the stdio MCP server (its meta.mainProgram is run).";
          };
          args = mkOption {
            type = types.listOf types.str;
            default = [ ];
            description = "Extra arguments passed to the MCP server.";
          };
          port = mkOption {
            type = types.port;
            description = "Local port mcp-proxy listens on (bound to 127.0.0.1, fronted by Traefik).";
          };
          environment = mkOption {
            type = types.attrsOf types.str;
            default = { };
            description = "NON-secret environment variables: they end up world-readable in the /nix/store unit file. Use `credentials` for secrets.";
          };
          credentials = mkOption {
            type = types.attrsOf types.path;
            default = { };
            example = { GRAFANA_SERVICE_ACCOUNT_TOKEN = "/run/secrets/mcp-grafana-token"; };
            description = ''
              ENV_VAR = secret file (e.g. a root-only sops path). Loaded with
              LoadCredential and exported by the start script, so the secret never
              reaches the store, argv or a file readable by the service user.
            '';
          };
          extraPackages = mkOption {
            type = types.listOf types.package;
            default = [ ];
            description = "Extra store paths made visible in the confinement chroot (only the ExecStart closure is by default).";
          };
          readOnlyPaths = mkOption {
            type = types.listOf types.str;
            default = [ ];
            description = "Host paths bind-mounted read-only into the chroot (BindReadOnlyPaths syntax, `-` = ignore if missing).";
          };
          stateful = mkOption {
            type = types.bool;
            default = false;
            description = ''
              Give the server a persistent StateDirectory (/var/lib/mcp-<name>, also
              persisted on the ephemeral root) used as HOME. Off by default: a writable
              HOME that survives restarts lets a compromised release plant code
              (e.g. Python .pth files) that outlives the package fix.
            '';
          };
          memoryMax = mkOption {
            type = types.str;
            default = "512M";
            description = "MemoryMax for the unit (swap is disabled).";
          };
          tasksMax = mkOption {
            type = types.int;
            default = 64;
            description = "TasksMax for the unit.";
          };
          cpuQuota = mkOption {
            type = types.str;
            default = "50%";
            description = "CPUQuota for the unit.";
          };
          network = mkOption {
            type = types.enum [ "none" "local" "internet" ];
            default = "none";
            description = ''
              Network access.
              "none": private network namespace, no egress at all.
              "local": host netns but only `localEndpoints` on loopback; no internet, no DNS.
              "internet": public internet (plus `localEndpoints`); LAN, VPNs,
              link-local and every other host-local service are blocked.
            '';
          };
          localEndpoints = mkOption {
            type = types.listOf endpointModule;
            default = [ ];
            description = "Host-local services (loopback address + TCP port) the server may connect to.";
          };
          hosts = mkOption {
            type = types.attrsOf types.str;
            default = { };
            example = { "grafana.fedeizzo.dev" = "127.0.0.1"; };
            description = "Extra /etc/hosts entries inside the chroot (hostname = address).";
          };
        };
      };

      isolatedServers = lib.filterAttrs (_: s: s.network == "none") cfg.servers;
      hostNetServers = lib.filterAttrs (_: s: s.network != "none") cfg.servers;

      # Never reachable from "internet" servers: LAN, docker, WireGuard (192.168.7.0/24),
      # tailscale/CGNAT, link-local (incl. 169.254.169.254 metadata), multicast, ULA.
      # Host-own addresses and other localhost services are blocked by the iptables
      # owner rule below, since localhost has to stay allowed for Traefik ingress.
      blockedRanges = [
        "link-local"
        "multicast"
        "0.0.0.0/8"
        "10.0.0.0/8"
        "100.64.0.0/10"
        "172.16.0.0/12"
        "192.168.0.0/16"
        "198.18.0.0/15"
        "240.0.0.0/4"
        "fc00::/7"
      ];

      mkUnit = name: server:
        let
          isolated = server.network == "none";
          internet = server.network == "internet";
          # Stateless servers get the private /tmp (wiped on every stop) as HOME.
          home = if server.stateful then "/var/lib/mcp-${name}" else "/tmp";

          hostsFile = pkgs.writeText "mcp-${name}-hosts" (''
            127.0.0.1 localhost
            ::1 localhost
          '' + lib.concatStrings (lib.mapAttrsToList (host: addr: "${addr} ${host}\n") server.hosts));
          # No nscd in the chroot: resolve from /etc/hosts first, then DNS via resolv.conf.
          nsswitchFile = pkgs.writeText "mcp-${name}-nsswitch.conf" ''
            hosts: files dns
          '';
          # Internet servers only need public names: use public resolvers (allowed by
          # blockedRanges) instead of the host's resolv.conf, which may point at a local or
          # tailnet resolver (Tailscale MagicDNS writes 100.100.100.100, inside 100.64.0.0/10).
          resolvFile = pkgs.writeText "mcp-${name}-resolv.conf" ''
            nameserver 1.1.1.1
            nameserver 9.9.9.9
            nameserver 2606:4700:4700::1111
          '';

          # Exports credentials, then execs mcp-proxy. Running through bash also
          # keeps args away from systemd's `%`/`$` specifier expansion.
          start = pkgs.writeShellScript "mcp-${name}-start" ''
            ${lib.concatStrings (lib.mapAttrsToList (var: _: ''
              export ${var}="$(< "$CREDENTIALS_DIRECTORY/${var}")"
            '') server.credentials)}
            exec ${lib.escapeShellArgs ([
              (lib.getExe cfg.proxyPackage)
              "--host"
              "127.0.0.1"
              "--port"
              (toString server.port)
              # Forward the unit environment (incl. exported credentials) to the server.
              "--pass-environment"
              "--"
              (lib.getExe server.package)
            ] ++ server.args)}
          '';
        in
        lib.nameValuePair "mcp-${name}" {
        description = "MCP server ${name} (streamable HTTP via mcp-proxy)";
        wantedBy = [ "multi-user.target" ];
        wants = lib.optional internet "network-online.target";
        after = lib.optional internet "network-online.target";

        environment = {
          HOME = home;
          # No user site-packages (.pth autoload) and no .pyc writes.
          PYTHONNOUSERSITE = "1";
          PYTHONDONTWRITEBYTECODE = "1";
        } // server.environment;

        # Chroot holding only the ExecStart store closure (mcp-proxy + server):
        # hides /persist, /var, /run (secrets, dbus, nscd, postgres sockets), /etc,
        # /home and unrelated store paths. full-apivfs also adds PrivateUsers and
        # private /dev, /proc, /sys, /tmp.
        confinement = {
          enable = true;
          mode = "full-apivfs";
          # No /bin/sh for payloads; the start script uses bash by store path.
          binSh = null;
          packages = server.extraPackages;
        };

        serviceConfig = {
          BindReadOnlyPaths = server.readOnlyPaths
            ++ lib.optionals (!isolated) [ "${hostsFile}:/etc/hosts" "${nsswitchFile}:/etc/nsswitch.conf" ]
            ++ lib.optional internet "${resolvFile}:/etc/resolv.conf";
          ExecStart = start;
          LoadCredential = lib.mapAttrsToList (var: path: "${var}:${path}") server.credentials;

          # Static user (not DynamicUser) so the iptables owner match below has a stable uid.
          User = "mcp-${name}";
          Group = "mcp-${name}";
          RemoveIPC = true;
          StateDirectory = lib.mkIf server.stateful "mcp-${name}";
          # Only store paths are executable: dropped payloads in /tmp or HOME can't run.
          NoExecPaths = [ "/" ];
          ExecPaths = [ "/nix/store" ];

          # Only the mcp-proxy listener may bind; no extra ports (wg0 is a trusted
          # interface, so a stray 0.0.0.0 listener would reach every WireGuard peer).
          # Implicit ephemeral binds from connect() are unaffected.
          SocketBindAllow = [ "tcp:${toString server.port}" ];
          SocketBindDeny = "any";

          # Resource limits.
          MemoryMax = server.memoryMax;
          MemorySwapMax = 0;
          TasksMax = server.tasksMax;
          CPUQuota = server.cpuQuota;
          LimitNOFILE = 4096;

          # Network. "none": own empty netns, reached only through the
          # mcp-<name>-ingress socket proxy. "local"/"internet": host netns;
          # localhost stays allowed for Traefik ingress and `localEndpoints`, the
          # iptables owner chain below rejects every other loopback connection.
          PrivateNetwork = isolated;
          IPAddressAllow = [ "localhost" ];
          IPAddressDeny = if internet then blockedRanges else [ "any" ];
          RestrictNetworkInterfaces = lib.mkIf (!isolated) (if internet then "~wg0 tailscale0" else "lo");

          WorkingDirectory = home;
          Restart = "on-failure";
          RestartSec = 5;

          # Hardening. MemoryDenyWriteExecute is left off on purpose: it breaks Node/JIT servers.
          CapabilityBoundingSet = "";
          LockPersonality = true;
          NoNewPrivileges = true;
          PrivateDevices = true;
          PrivateTmp = true;
          ProtectClock = true;
          ProtectControlGroups = true;
          ProtectHome = true;
          ProtectHostname = true;
          ProtectKernelLogs = true;
          ProtectKernelModules = true;
          ProtectKernelTunables = true;
          ProtectProc = "invisible";
          ProtectSystem = "strict";
          RestrictAddressFamilies = [ "AF_INET" "AF_INET6" "AF_UNIX" ];
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          SystemCallArchitectures = "native";
          SystemCallFilter = [ "@system-service" "~@privileged" ];
          UMask = "0077";
        };
      };

      iptablesFor = address: if lib.hasInfix ":" address then "ip6tables" else "iptables";
    in
    {
      options.fi.mcp.proxyPackage = mkOption {
        type = types.package;
        default = pkgs.mcp-proxy;
        description = "mcp-proxy package wrapping each stdio server.";
      };

      options.fi.mcp.servers = mkOption {
        type = types.attrsOf serverModule;
        default = { };
        description = "MCP servers served at https://mcp.fedeizzo.dev/<name>/mcp (internal only).";
      };

      config = {
        assertions = lib.mapAttrsToList (name: server: {
          assertion = server.network != "none" || server.localEndpoints == [ ];
          message = "fi.mcp.servers.${name}: localEndpoints need network = \"local\" or \"internet\".";
        }) cfg.servers;

        users.users = lib.mapAttrs' (name: _: lib.nameValuePair "mcp-${name}" {
          isSystemUser = true;
          group = "mcp-${name}";
        }) cfg.servers;
        users.groups = lib.mapAttrs' (name: _: lib.nameValuePair "mcp-${name}" { }) cfg.servers;

        # network = "none": a host-netns socket on 127.0.0.1:<port> for Traefik,
        # forwarded by systemd-socket-proxyd running inside the server's netns.
        systemd.sockets = lib.mapAttrs' (name: server: lib.nameValuePair "mcp-${name}-ingress" {
          description = "Ingress socket for isolated MCP server ${name}";
          wantedBy = [ "sockets.target" ];
          listenStreams = [ "127.0.0.1:${toString server.port}" ];
        }) isolatedServers;

        systemd.services = lib.mapAttrs' mkUnit cfg.servers
          // lib.mapAttrs' (name: server: lib.nameValuePair "mcp-${name}-ingress" {
          description = "Ingress proxy into the network namespace of mcp-${name}";
          bindsTo = [ "mcp-${name}.service" ];
          after = [ "mcp-${name}.service" ];
          unitConfig.JoinsNamespaceOf = "mcp-${name}.service";
          serviceConfig = {
            ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd --exit-idle-time=5min 127.0.0.1:${toString server.port}";
            PrivateNetwork = true;
            DynamicUser = true;
            CapabilityBoundingSet = "";
            LockPersonality = true;
            MemoryDenyWriteExecute = true;
            NoNewPrivileges = true;
            PrivateDevices = true;
            ProtectHome = true;
            ProtectProc = "invisible";
            ProtectSystem = "strict";
            RestrictAddressFamilies = [ "AF_INET" "AF_UNIX" ];
            RestrictNamespaces = true;
            SystemCallArchitectures = "native";
            SystemCallFilter = [ "@system-service" "~@privileged" "~@resources" ];
            MemoryMax = "64M";
            TasksMax = 16;
          };
        }) isolatedServers;

        # network = "local"/"internet": reject NEW connections from the server's uid
        # over lo, except to its `localEndpoints`. Covers every other localhost service
        # and all host-own addresses (LAN, WG, public v6), which route via lo.
        # Replies to Traefik are ESTABLISHED and still pass.
        networking.firewall.extraCommands = lib.mkIf (hostNetServers != { }) (''
          ip46tables -N mcp-egress 2>/dev/null || ip46tables -F mcp-egress
          ip46tables -C OUTPUT -j mcp-egress 2>/dev/null || ip46tables -A OUTPUT -j mcp-egress
        '' + lib.concatStrings (lib.mapAttrsToList (name: server:
          lib.concatMapStrings (e: ''
            ${iptablesFor e.address} -A mcp-egress -o lo -m owner --uid-owner mcp-${name} -p tcp -d ${e.address} --dport ${toString e.port} -j ACCEPT
          '') server.localEndpoints + ''
            ip46tables -A mcp-egress -o lo -m owner --uid-owner mcp-${name} -m conntrack --ctstate NEW -j REJECT
          '') hostNetServers));
        networking.firewall.extraStopCommands = lib.mkIf (hostNetServers != { }) ''
          ip46tables -D OUTPUT -j mcp-egress 2>/dev/null || true
          ip46tables -F mcp-egress 2>/dev/null || true
          ip46tables -X mcp-egress 2>/dev/null || true
        '';

        # All servers share mcp.fedeizzo.dev; Traefik routes /<name>/... to each unit
        # and strips the prefix, so clients use https://mcp.fedeizzo.dev/<name>/mcp.
        # Only streamable HTTP works behind the prefix: mcp-proxy's SSE transport
        # advertises an absolute /messages/ endpoint that loses it.
        fi.services = lib.mapAttrsToList (name: server: {
          name = "mcp-${name}";
          subdomain = "mcp";
          pathPrefix = "/${name}";
          inherit (server) port;
          dashboardSection = "AI";
          # No browsable UI, and `/` returns 404 so Gatus' root check would always fail.
          shouldBeInDashboard = false;
          shouldMonitorUptime = false;
          toPersist = lib.optional server.stateful {
            directory = "/var/lib/mcp-${name}";
            user = "mcp-${name}";
            group = "mcp-${name}";
            mode = "u=rwx,g=,o=";
          };
          toBackup = [ ];
        }) cfg.servers;
      };
    };
}
