# Log store on homelab, fed by the journal shipper on every server (./alloy.n.nix).
# Queried from Grafana (the data source is provisioned here) or with `logcli`.
#
# No authentication: the firewall opens the port on tailscale0 only, where the Headscale ACL
# lets just tag:server reach it (headscale.n.nix).
{
  flake.modules.nixos.loki = { config, lib, pkgs, ... }:
    let
      port = 3100;
      # On the secondary disk, not under /persist: logs are disposable, so no backup.
      dataDir = "/data/loki";
    in
    {
      services.loki = {
        enable = true;
        inherit dataDir;
        configuration = {
          auth_enabled = false;
          analytics.reporting_enabled = false;

          server = {
            http_listen_port = port;
            grpc_listen_address = "127.0.0.1";
            grpc_listen_port = 3101; # the default, 9095, is headscale's metrics port
            log_level = "warn";
          };

          common = {
            path_prefix = dataDir;
            replication_factor = 1;
            storage.filesystem = {
              chunks_directory = "${dataDir}/chunks";
              rules_directory = "${dataDir}/rules";
            };
            ring = {
              instance_addr = "127.0.0.1";
              kvstore.store = "inmemory";
            };
          };

          # Without it the query frontend advertises the LAN address, where gRPC doesn't
          # listen, and every query fails.
          frontend.address = "127.0.0.1";

          schema_config.configs = [{
            # Before the oldest log ever sent: Loki answers 500 to older entries, and the
            # shipper would retry them forever.
            from = "2026-01-01";
            store = "tsdb";
            object_store = "filesystem";
            schema = "v13";
            index = { prefix = "index_"; period = "24h"; };
          }];

          # The compactor deletes expired logs; without it retention_period does nothing.
          compactor = {
            working_directory = "${dataDir}/compactor";
            retention_enabled = true;
            delete_request_store = "filesystem";
          };
          limits_config = {
            retention_period = "720h"; # 30 days, as Prometheus
            # Room for a server that sends its backlog after an outage (defaults: 4 and 6 MB/s,
            # 3 MB/s per stream).
            ingestion_rate_mb = 32;
            ingestion_burst_size_mb = 64;
            per_stream_rate_limit = "16MB";
            per_stream_rate_limit_burst = "32MB";
          };
        };
      };

      # /data mounts with nofail, after activation: creating the home then would put it on the
      # root file system. The service creates it once the disk is mounted, and stays down
      # without the disk.
      users.users.loki.createHome = lib.mkForce false;
      systemd.services.loki = {
        unitConfig.RequiresMountsFor = [ "/data" ];
        serviceConfig = {
          WorkingDirectory = lib.mkForce "-${dataDir}";
          ExecStartPre = "+${lib.getExe' pkgs.coreutils "install"} -d -o loki -g loki -m 0700 ${dataDir}";
        };
      };

      networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ port ];

      services.grafana.provision = {
        enable = true;
        datasources.settings.datasources = [{
          name = "Loki";
          uid = "loki-homelab";
          type = "loki";
          access = "proxy";
          url = "http://127.0.0.1:${toString port}";
        }];
      };
    };
}
