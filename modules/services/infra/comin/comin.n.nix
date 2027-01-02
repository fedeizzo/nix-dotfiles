{
  flake-file.inputs.comin = {
    url = "github:nlewo/comin";
    inputs.nixpkgs.follows = "nixpkgs";
  };

  flake.modules.nixos.comin = { inputs, config, lib, pkgs, hostname, ... }: {
    imports = [ inputs.comin.nixosModules.comin ];

    services.comin = {
      enable = true;
      package = inputs.comin.packages.${pkgs.stdenv.hostPlatform.system}.comin;
      inherit hostname;
      debug = false;
      evalTimeout = 600;
      buildTimeout = 7200;
      exporter = {
        listen_address = "127.0.0.1";
        openFirewall = false;
      };
      remotes = [
        {
          name = "origin";
          url = "https://github.com/fedeizzo/nix-dotfiles.git";
          branches = {
            # Only tried: the rollback guard (rollback-guard.n.nix) makes a healthy system permanent.
            # Same for the testing branch, testing-<host>.
            main = {
              name = "main";
              operation = "test";
            };
          };
          poller.period = 60;
        }
      ];
    };

    fi.services = lib.optionals config.services.comin.enable [
      {
        name = "comin";
        port = config.services.comin.exporter.port;
        dashboardSection = "Tools";
        shouldBehindReverseProxy = false;
        shouldMonitorUptime = false;
        shouldBeInDashboard = false;
        toPersist = [
          {
            directory = "/var/lib/comin";
            user = "root";
            group = "root";
            mode = "u=rwx,g=,o=";
          }
          {
            directory = "/var/lib/comin-guard";
            user = "root";
            group = "root";
            mode = "u=rwx,g=,o=";
          }
        ];
        toBackup = [ "/persist/var/lib/comin" ];
      }
    ];

    services.prometheus.scrapeConfigs = lib.mkIf
      (config.services.comin.enable && config.services.prometheus.enable) [
      {
        job_name = "comin";
        static_configs = [{
          targets = [ "127.0.0.1:${toString config.services.comin.exporter.port}" ];
        }];
      }
    ];
  };
}
