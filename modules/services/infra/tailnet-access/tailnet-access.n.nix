# Tailnet access to internal services, per audience.
#
# An audience is a set of tailnet groups (besides the owner, who is in every audience). Each
# audience has a fixed IP on homelab's loopback, advertised to the tailnet as a subnet route.
# A non-exposed service (fi.services) lives on the IP of its audience (its `groups`):
#   - Traefik: one entrypoint per audience IP, carrying only that audience's routers.
#   - Headscale: each group is granted tcp:443 to the audience IPs it belongs to; the owner to all.
#   - DNS (dns-updater): <svc>.fedeizzo.dev → its audience IP.
# So the tailnet itself decides who reaches which IP; Traefik only routes. Processes and
# host-network containers on homelab reach the same IPs locally (lo), without the tailnet.
# Migration plan: plan.md at the repo root.
{
  flake.modules.nixos.tailnet-access = { config, lib, pkgs, ... }:
    let
      cfg = config.fi.tailnet;

      internalServices = builtins.filter (s: s.shouldBehindReverseProxy && !s.isExposed) config.fi.services;
      audienceKey = groups: lib.concatStringsSep "+" (lib.sort lib.lessThan (lib.unique groups));
      ips = lib.attrValues cfg.audiences;
    in
    {
      options.fi.tailnet = {
        groups = lib.mkOption {
          type = lib.types.attrsOf (lib.types.listOf lib.types.str);
          default = { };
          example = { media = [ "alice" "bob" ]; };
          description = ''
            Tailnet groups for other people, keyed by their Authentik group name (members may log in
            to Headscale). Headscale doesn't read OIDC groups, so members are listed here too, by
            Authentik username. Revoking: remove the user here (deploy) AND delete their nodes on
            homelab (`headscale nodes list --user <name>`, `headscale nodes delete -i <id>`):
            allowed_groups is only checked at login.
          '';
        };

        prefix = lib.mkOption {
          type = lib.types.str;
          default = "10.254.254.0/29";
          description = "Subnet holding the audience IPs, advertised by homelab as a tailnet route.";
        };

        audiences = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          default = { "" = "10.254.254.1"; };
          description = ''
            Fixed IP per audience, keyed by its sorted group names joined with "+" ("" = owner
            only). Keep keys and IPs stable: services' DNS records point at them.
          '';
        };

        # Derived, for traefik / headscale / dns-updater.
        serviceIp = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          readOnly = true;
          default = builtins.listToAttrs (map
            (s: lib.nameValuePair s.name (cfg.audiences.${audienceKey s.groups} or ""))
            internalServices);
          description = "Audience IP of each non-exposed service.";
        };
        entrypointOf = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          readOnly = true;
          default = lib.mapAttrs' (key: ip: lib.nameValuePair ip
            ("tailnet-" + (if key == "" then "owner" else lib.replaceStrings [ "+" ] [ "-" ] key)))
            cfg.audiences;
          description = "Traefik entrypoint name of each audience IP.";
        };
      };

      config = {
        assertions =
          let
            missing = lib.unique (map (s: audienceKey s.groups)
              (builtins.filter (s: !(cfg.audiences ? ${audienceKey s.groups})) internalServices));
            unknownGroups = lib.unique (lib.concatMap (s: builtins.filter (g: !(cfg.groups ? ${g})) s.groups) config.fi.services);
            exposedWithGroups = map (s: s.name) (builtins.filter (s: s.groups != [ ] && !(lib.elem s internalServices)) config.fi.services);
            # Services sharing a hostname (pathPrefix) need the same audience: DNS has one answer.
            hostIps = lib.groupBy (s: s.defaultHost) (builtins.filter (s: s.useDefaultDomain) internalServices);
            splitHosts = lib.attrNames (lib.filterAttrs
              (_: ss: lib.length (lib.unique (map (s: cfg.serviceIp.${s.name}) ss)) > 1) hostIps);
            badKeys = builtins.filter (k: k != "" && lib.any (g: !(cfg.groups ? ${g})) (lib.splitString "+" k))
              (lib.attrNames cfg.audiences);
          in
          [
            { assertion = missing == [ ]; message = "tailnet-access: no fi.tailnet.audiences entry for group sets: ${lib.concatMapStringsSep ", " (k: if k == "" then "\"\" (owner only)" else "\"${k}\"") missing}"; }
            { assertion = unknownGroups == [ ]; message = "tailnet-access: fi.services.groups uses groups missing from fi.tailnet.groups: ${toString unknownGroups}"; }
            { assertion = exposedWithGroups == [ ]; message = "tailnet-access: groups on services not served on the tailnet (exposed or not behind Traefik): ${toString exposedWithGroups}"; }
            { assertion = splitHosts == [ ]; message = "tailnet-access: services sharing a hostname have different audiences: ${toString splitHosts}"; }
            { assertion = badKeys == [ ]; message = "tailnet-access: fi.tailnet.audiences keys name unknown groups: ${toString badKeys}"; }
            { assertion = lib.length (lib.unique ips) == lib.length ips; message = "tailnet-access: audience IPs must be unique"; }
          ];

        # Audience IPs on loopback, before Traefik binds them.
        systemd.services.tailnet-audience-ips = {
          description = "Tailnet audience IPs on loopback";
          wantedBy = [ "multi-user.target" "traefik.service" ];
          before = [ "traefik.service" ];
          after = [ "network-pre.target" ];
          path = [ pkgs.iproute2 ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
          };
          script = lib.concatMapStrings (ip: "ip addr replace ${ip}/32 dev lo\n") ips;
          preStop = lib.concatMapStrings (ip: "ip addr del ${ip}/32 dev lo || true\n") ips;
        };
        systemd.services.traefik = {
          after = [ "tailnet-audience-ips.service" ];
          wants = [ "tailnet-audience-ips.service" ];
        };

        # Advertise the audience IPs to the tailnet (approved by Headscale's autoApprovers).
        services.tailscale.extraSetFlags = [ "--advertise-routes=${cfg.prefix}" ];

        # Audience IPs are reachable only from the tailnet and from homelab itself: eth0 allows
        # 443 by port and Linux accepts packets for any local IP on any interface.
        networking.firewall = {
          extraCommands = ''
            iptables -I nixos-fw 1 -d ${cfg.prefix} -j nixos-fw-refuse
            iptables -I nixos-fw 1 -i tailscale0 -d ${cfg.prefix} -j nixos-fw-accept
            iptables -I nixos-fw 1 -i lo -d ${cfg.prefix} -j nixos-fw-accept
          '';
          extraStopCommands = ''
            iptables -D nixos-fw -i lo -d ${cfg.prefix} -j nixos-fw-accept 2>/dev/null || true
            iptables -D nixos-fw -i tailscale0 -d ${cfg.prefix} -j nixos-fw-accept 2>/dev/null || true
            iptables -D nixos-fw -d ${cfg.prefix} -j nixos-fw-refuse 2>/dev/null || true
          '';
        };
      };
    };
}
