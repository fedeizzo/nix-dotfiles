{
  # Homelab MCP server definitions. The `fi.mcp.servers` option is in ./module.n.nix.
  flake.modules.nixos.mcp = { config, pkgs, pkgs-unstable, inputs, ... }:
    let
      grafanaPort = config.services.grafana.settings.server.http_port;
      hassPort = config.services.home-assistant.config.http.server_port;
      nextcloudPort = 8180; # nginx virtual host (nextcloud.n.nix)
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

        # GitHub (repos, issues, PRs, actions, ...) through the GitHub API. What it may
        # do is bounded by the token: use a fine-grained PAT limited to the repos and
        # permissions you want reachable, since the endpoint has no auth of its own.
        github = {
          package = pkgs-unstable.github-mcp-server;
          port = 38104;
          args = [ "stdio" ];
          network = "internet";
          # the chroot holds only the ExecStart closure: no /etc/ssl, so Go TLS fails
          # ("failed to verify certificate") without an explicit CA bundle
          extraPackages = [ pkgs.cacert ];
          environment.SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          credentials.GITHUB_PERSONAL_ACCESS_TOKEN = config.sops.secrets.mcp-github-token.path;
        };

        # Lunch Money (transactions, budgets, categories, ...) through its API.
        # Read/write: the server also exposes create, update and delete tools.
        lunchmoney = {
          package = pkgs-unstable.callPackage ./lunchmoney-mcp.package { };
          port = 38105;
          network = "internet";
          # Attachment uploads take a server-side file path. Confine them to a directory
          # that doesn't exist in the chroot, so the tool can't read any file.
          environment.LUNCHMONEY_ATTACHMENTS_DIR = "/var/empty/lunchmoney";
          # nixpkgs' Node uses the system CA store, absent from the chroot (see github above)
          extraPackages = [ pkgs.cacert ];
          environment.SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          credentials.LUNCHMONEY_API_TOKEN = config.sops.secrets.mcp-lunchmoney-token.path;
        };

        # Nextcloud calendars and tasks (CalDAV): list, create, update, complete, delete.
        # Password: a Nextcloud app password, without file system access.
        nextcloud = {
          package = pkgs-unstable.callPackage ./caldav-mcp.package { };
          port = 38106;
          # no-send: events with attendees are read-only, since changing them emails people
          args = [ "--access" "no-send" ];
          network = "local";
          localEndpoints = [{ address = "127.0.0.1"; port = nextcloudPort; }];
          # Nextcloud only answers to its trusted domain: call it by name, on loopback. The
          # server refuses plain http to a name unless told otherwise; it never leaves the host.
          hosts."nextcloud.fedeizzo.dev" = "127.0.0.1";
          environment = {
            CALDAV_BASE_URL = "http://nextcloud.fedeizzo.dev:${toString nextcloudPort}/remote.php/dav";
            CALDAV_ALLOW_INSECURE_HTTP = "true";
            CALDAV_USERNAME = "fedeizzo";
          };
          credentials.CALDAV_PASSWORD = config.sops.secrets.mcp-nextcloud-password.path;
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
      sops.secrets.mcp-github-token = {
        format = "yaml";
        mode = "0400";
        sopsFile = ./mcp-homelab-secrets.yaml;
        restartUnits = [ "mcp-github.service" ];
      };
      sops.secrets.mcp-lunchmoney-token = {
        format = "yaml";
        mode = "0400";
        sopsFile = ./mcp-homelab-secrets.yaml;
        restartUnits = [ "mcp-lunchmoney.service" ];
      };
      sops.secrets.mcp-nextcloud-password = {
        format = "yaml";
        mode = "0400";
        sopsFile = ./mcp-homelab-secrets.yaml;
        restartUnits = [ "mcp-nextcloud.service" ];
      };
    };
}
