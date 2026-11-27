{
  # Homelab MCP server definitions. The `fi.mcp.servers` option is in ./module.n.nix.
  flake.modules.nixos.mcp = { config, pkgs-unstable, inputs, ... }:
    let
      grafanaPort = config.services.grafana.settings.server.http_port;
      hassPort = config.services.home-assistant.config.http.server_port;
    in
    {
      imports = [ inputs.self.modules.nixos.fi-mcp ];

      # Stable's python `mcp` and mcp-proxy are too old for current servers.
      fi.mcp.proxyPackage = pkgs-unstable.mcp-proxy;

      fi.mcp.servers = {
        # NixOS / Home Manager / nix-darwin options and packages search.
        nixos = {
          package = pkgs-unstable.mcp-nixos;
          port = 38101;
          network = "internet";
        };

        # Read/write Grafana (dashboards, alerting, annotations, ...); user/team admin
        # tools stay off. Use an Editor service account token.
        grafana = {
          package = pkgs-unstable.mcp-grafana;
          port = 38102;
          args = [ "--disable-admin" ];
          network = "local";
          localEndpoints = [{ address = "127.0.0.1"; port = grafanaPort; }];
          # Grafana enforces its domain (enforce_domain), so call it by name, on loopback.
          hosts."grafana.fedeizzo.dev" = "127.0.0.1";
          environment.GRAFANA_URL = "http://grafana.fedeizzo.dev:${toString grafanaPort}";
          credentials.GRAFANA_SERVICE_ACCOUNT_TOKEN = config.sops.secrets.mcp-grafana-token.path;
        };

        # Full Home Assistant control (states, services, automations, config).
        # Listens on [::1] only. Token: long-lived access token of an admin user,
        # since editing automations/config needs admin.
        hass = {
          package = pkgs-unstable.ha-mcp;
          port = 38103;
          network = "local";
          localEndpoints = [{ address = "::1"; port = hassPort; }];
          environment.HOMEASSISTANT_URL = "http://[::1]:${toString hassPort}";
          credentials.HOMEASSISTANT_TOKEN = config.sops.secrets.mcp-hass-token.path;
        };
      };

      # Root-only: LoadCredential reads them as root before dropping to the service user.
      sops.secrets.mcp-grafana-token = {
        format = "yaml";
        mode = "0400";
        sopsFile = ./mcp-homelab-secrets.yaml;
        restartUnits = [ "mcp-grafana.service" ];
      };
      sops.secrets.mcp-hass-token = {
        format = "yaml";
        mode = "0400";
        sopsFile = ./mcp-homelab-secrets.yaml;
        restartUnits = [ "mcp-hass.service" ];
      };
    };
}
