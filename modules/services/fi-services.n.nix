{
  flake.modules.nixos.fi-services = { pkgs, config, lib, ... }:
    with lib;
    let
      directory = types.submodule ({ config, ... }: {
        options = {
          directory = mkOption { type = types.str; };
          user = mkOption { type = types.nullOr types.str; };
          group = mkOption { type = types.nullOr types.str; };
          mode = mkOption { type = types.nullOr types.str; };
        };
      });

      serviceModule = types.submodule ({ config, ... }: {
        options = {
          # for the reverse proxy and the dns configuration
          name = mkOption { type = types.str; };
          subdomain = mkOption { type = types.nullOr types.str; default = config.name; };
          host = mkOption { type = types.str; default = "localhost"; };
          port = mkOption { type = types.int; };
          path = mkOption { type = types.str; default = ""; };
          # route only <host><pathPrefix>/... to this service and strip the prefix
          # before forwarding, so several services can share one hostname
          pathPrefix = mkOption { type = types.nullOr types.str; default = null; };
          isExposed = mkOption { type = types.bool; default = false; };
          # extra full hostnames (outside fedeizzo.dev) routed to this service
          extraHosts = mkOption { type = types.listOf types.str; default = [ ]; };
          # false: serve only on extraHosts, no <subdomain>.fedeizzo.dev
          useDefaultDomain = mkOption { type = types.bool; default = true; };
          defaultHost = mkOption {
            type = types.str;
            readOnly = true;
            default = lib.concatStringsSep "." (lib.optional (config.subdomain != null) config.subdomain ++ [ "fedeizzo.dev" ]);
          };
          # every hostname the service answers on, first one is the canonical url
          hosts = mkOption {
            type = types.listOf types.str;
            readOnly = true;
            default = lib.optional config.useDefaultDomain config.defaultHost ++ config.extraHosts;
          };
          authType = mkOption { type = (types.enum [ "proxy" "none" ]); default = "none"; };
          # true: no X-Frame-Options, so any site can embed the service in an iframe (clickjacking risk)
          allowFraming = mkOption { type = types.bool; default = false; };
          # Tailnet groups (besides the owner) allowed to use this non-exposed service. The set of
          # groups picks the service's audience IP (fi.tailnet.audiences, tailnet-access.n.nix).
          groups = mkOption { type = types.listOf types.str; default = [ ]; };
          dashboardSection = mkOption { type = types.str; };
          dashboardIcon = mkOption { type = types.str; default = "${config.name}"; };
          shouldMonitorUptime = mkOption { type = types.bool; default = true; };
          shouldBehindReverseProxy = mkOption { type = types.bool; default = true; };
          shouldBeInDashboard = mkOption { type = types.bool; default = true; };
          # for impermenance and restic
          toPersist = mkOption { type = types.listOf directory; default = [ ]; };
          toBackup = mkOption { type = types.listOf types.str; default = [ ]; };
        };
      });
    in
    {
      options.fi = {
        services = mkOption {
          type = types.listOf serviceModule;
        };
      };
    };
}
