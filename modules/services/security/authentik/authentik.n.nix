{
  flake-file.inputs.authentik-nix.url = "github:nix-community/authentik-nix";

  flake.modules.nixos.authentik = { config, lib, ... }: {
    services = {
      authentik = {
        enable = true;
        createDatabase = false;
        nginx.enable = false;
        environmentFile = config.sops.secrets.authentik-env.path;

        settings = {
          email = {
            host = "smtp.fastmail.com";
            port = 456;
            use_ssl = true;
            from = "authentik@fedeizzo.dev";
            # username and password are in the secrets
          };

          postgresql = {
            host = "localhost";
            name = "authentik";
            user = "authentik";
            port = 5432;
            # password is in the secrets
          };

          redis = { db = 1; };

          error_reporting = { enabled = false; };
          disable_startup_analytics = true;
          disable_update_check = true;
        };
      };
    };

    # createDatabase = false drops authentik-nix's ordering on PostgreSQL: without it,
    # migrate raced the server at boot ("the database system is starting up") and took
    # authentik and the worker down with it. postgresql.target is reached once the server
    # accepts connections and postgresql-setup has run.
    systemd.services.authentik-migrate = {
      requires = [ "postgresql.target" ];
      after = [ "postgresql.target" ];
    };

    # for consistent backup
    systemd.services.authentik-migrate.serviceConfig = {
      DynamicUser = lib.mkForce false;
      User = "authentik";
      Group = "authentik";
    };
    systemd.services.authentik-worker.serviceConfig = {
      DynamicUser = lib.mkForce false;
      User = "authentik";
      Group = "authentik";
    };
    systemd.services.authentik.serviceConfig = {
      DynamicUser = lib.mkForce false;
      User = "authentik";
      Group = "authentik";
    };

    sops.secrets.authentik-env = lib.mkIf config.services.authentik.enable {
      format = "dotenv";
      sopsFile = ./authentik-homelab-secrets.env;
      mode = "0400";
      key = ""; # to map the whole file as a secret
      # owner = config.systemd.services.authentik
    };

    fi.services = [
      {
        name = "authentik";
        subdomain = "auth";
        isExposed = true;
        extraHosts = [ "auth.gufo.blog" ];
        port = 9000;
        path = "/outpost.goauthentik.io";
        dashboardSection = "Management";
        toPersist = [
          {
            directory = "/var/lib/authentik";
            user = "authentik";
            group = "authentik";
            mode = "u=rwx,g=,o=";
          }
        ];
        toBackup = [
          "/persist/var/lib/authentik/media"
        ];
      }
    ];

    users.users.authentik = {
      uid = 378;
      group = "authentik";
      isSystemUser = true;
    };
    users.groups.authentik.gid = 378;
  };
}
