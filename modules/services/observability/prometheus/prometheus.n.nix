{
  flake.modules.nixos.prometheus = { config, lib, inputs, hostname, ... }:
  let
    # Compute nodes running the metrics-exporters module, scraped over the tailnet.
    remoteHosts = [ "forge" "kronos" ];
    tailnetTarget = host: port: "${host}.ts.fedeizzo.dev:${toString port}";
    # One static config per host, labelled with the host name rather than host:port.
    perHost = port: localTarget:
      [{ targets = [ localTarget ]; labels.instance = hostname; }]
      ++ map (host: { targets = [ (tailnetTarget host port) ]; labels.instance = host; }) remoteHosts;
    nodePort = config.services.prometheus.exporters.node.port;
    systemdPort = config.services.prometheus.exporters.systemd.port;
    llamaSwapPort = 11435;
    # One target per llama-swap model and host: gufo's /metrics through llama-swap's
    # /upstream passthrough, which never loads a model (upstream.ignorePaths in
    # llama-swap.n.nix): an unloaded model answers 409 and shows as down.
    gufoTargets = host: target: llamaSwapConfig:
      map (model: {
        targets = [ target ];
        labels = {
          instance = host;
          inherit model;
          __metrics_path__ = "/upstream/${model}/metrics";
        };
      }) (builtins.attrNames llamaSwapConfig.services.llama-swap.settings.models);
  in
  {
    services.prometheus = {
      enable = true;
      retentionTime = "30d";
      alertmanagers = [ ];
      exporters = {
        systemd.enable = true;
        node.enable = true;
        smartctl = {
          enable = true;
          devices = [ "/dev/nvme0" "/dev/nvme1" ];
        };
        restic = {
          enable = true;
          repository = "b2:fedeizzo-homelab-backup";
          environmentFile = config.sops.secrets.backblaze-credentials.path;
          passwordFile = config.sops.secrets.restic-password.path;
          refreshInterval = 43200; # 12h
        };
        # postrges = { TODO
        #   enable = true;
        # };
      };
      scrapeConfigs = [
        {
          job_name = "systemd";
          static_configs = perHost systemdPort "127.0.0.1:${toString systemdPort}";
        }
        {
          job_name = "${hostname}";
          static_configs = [{
            targets = [ "127.0.0.1:${toString nodePort}" ];
          }];
        }
        {
          job_name = "llama-swap";
          static_configs = perHost llamaSwapPort "127.0.0.1:${toString llamaSwapPort}";
        }
        {
          job_name = "gufo";
          static_configs =
            gufoTargets hostname "127.0.0.1:${toString llamaSwapPort}" config
            ++ lib.concatMap
              (host: gufoTargets host (tailnetTarget host llamaSwapPort) inputs.self.nixosConfigurations.${host}.config)
              remoteHosts;
        }
      ] ++ map (host: {
        # Same shape as the homelab node job above: one job per host, so the
        # existing node dashboards switch between hosts with their job selector.
        job_name = host;
        static_configs = [{ targets = [ (tailnetTarget host nodePort) ]; labels.instance = host; }];
      }) remoteHosts ++ [
        {
          job_name = "traefik";
          static_configs = [{
            targets = [ "127.0.0.1:8082" ];
          }];
        }
        
        {
          job_name = "smartctl";
          static_configs = [{
            targets = [ "127.0.0.1:${toString config.services.prometheus.exporters.smartctl.port}" ];
          }];
        }
        {
          job_name = "restic";
          static_configs = [{
            targets = [ "127.0.0.1:${toString config.services.prometheus.exporters.restic.port}" ];
          }];
        }
        {
          job_name = "blocky";
          static_configs = [{
            targets = [ "127.0.0.1:${toString config.services.blocky.settings.ports.http}" ];
          }];
        }
      ];
      stateDir = "prometheus2";
    };
  };
}
