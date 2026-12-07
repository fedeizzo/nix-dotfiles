# tailnet-authz: per-service authorization for Traefik's tailnet entrypoint.
# Traefik asks it (forwardAuth, one middleware per service with the service name fixed) whether
# the connecting tailnet node may use that service. It answers from the peer capabilities that
# Headscale granted the node (tailscaled LocalAPI whois), so permissions live only in the
# Headscale policy, generated from fi.services. Denies by default. See main.go.
{
  flake.modules.nixos.tailnet-authz = { config, lib, pkgs, ... }:
    let
      cfg = config.fi.tailnetAuthz;

      package = pkgs.buildGoModule {
        pname = "tailnet-authz";
        version = "0.1.0";
        src = lib.fileset.toSource {
          root = ./.;
          fileset = lib.fileset.unions [ ./go.mod ./main.go ./main_test.go ];
        };
        vendorHash = null; # stdlib only
        meta.mainProgram = "tailnet-authz";
      };
    in
    {
      options.fi.tailnetAuthz = {
        port = lib.mkOption {
          type = lib.types.port;
          default = 9123;
          description = "Loopback port Traefik's forwardAuth middlewares call.";
        };
        capability = lib.mkOption {
          type = lib.types.str;
          default = "fedeizzo.dev/cap/svc";
          description = "Peer capability (Headscale app grant) listing the services a node may use.";
        };
      };

      config.systemd.services.tailnet-authz = {
        description = "Tailnet per-service authorization for Traefik";
        wantedBy = [ "multi-user.target" ];
        after = [ "tailscaled.service" ];
        wants = [ "tailscaled.service" ];
        serviceConfig = {
          ExecStart = lib.escapeShellArgs [
            (lib.getExe package)
            "-listen"
            "127.0.0.1:${toString cfg.port}"
            "-cap"
            cfg.capability
          ];
          Restart = "always";
          RestartSec = "2s";

          DynamicUser = true;
          # Only loopback (Traefik) in, only the tailscaled unix socket out.
          RestrictAddressFamilies = [ "AF_INET" "AF_UNIX" ];
          IPAddressAllow = [ "localhost" ];
          IPAddressDeny = [ "any" ];
          CapabilityBoundingSet = "";
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateDevices = true;
          ProtectKernelTunables = true;
          ProtectKernelModules = true;
          ProtectKernelLogs = true;
          ProtectControlGroups = true;
          ProtectClock = true;
          ProtectHostname = true;
          ProtectProc = "invisible";
          ProcSubset = "pid";
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          MemoryDenyWriteExecute = true;
          RemoveIPC = true;
          SystemCallArchitectures = "native";
          SystemCallFilter = [ "@system-service" "~@privileged" "~@resources" ];
          UMask = "0077";
        };
      };
    };
}
