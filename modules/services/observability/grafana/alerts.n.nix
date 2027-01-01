# Grafana alert rules on the servers' metrics (Prometheus) and journals (Loki), sent to the same
# ntfy topic as Gatus.
#
# ntfy is the default route, so rules made in the UI go there too. The policy below replaces the
# whole notification policy tree: add routes here, not in the UI.
# Grafana expands `$` in provisioning files: use `{{ .Labels.x }}`, not `{{ $labels.x }}`.
{
  flake.modules.nixos.grafana-alerts = { config, lib, ... }:
    let
      prometheus = "adv7z73v58c1sa"; # uid the data source got in the UI, used by the dashboards
      loki = "loki-homelab"; # ../loki/loki.n.nix

      # Fires for every series of `expr` above `above`, once it has lasted `for`.
      mkRule = { uid, title, datasource, expr, above ? 0, for, onError ? "KeepLast", summary }: {
        inherit uid title for;
        condition = "C";
        data = [
          {
            refId = "A";
            datasourceUid = datasource;
            relativeTimeRange = { from = 600; to = 0; };
            model = {
              refId = "A";
              inherit expr;
              instant = true;
              range = false;
              queryType = "instant";
            };
          }
          {
            refId = "C";
            datasourceUid = "__expr__";
            model = {
              refId = "C";
              type = "threshold";
              expression = "A";
              conditions = [{ evaluator = { type = "gt"; params = [ above ]; }; }];
            };
          }
        ];
        noDataState = "OK"; # no series: nothing is wrong
        # Prometheus and Loki restart with every deploy, so most rules ride out a failed query.
        # The "No logs" and "No metrics" rules set "Alerting" instead: after their `for`, they
        # report a data source that stays broken, which would otherwise silence every rule.
        execErrState = onError;
        annotations = { inherit summary; };
      };

      rules = [
        {
          uid = "unit-failed";
          title = "Unit failed";
          datasource = prometheus;
          expr = ''systemd_unit_state{state="failed"} == 1'';
          for = "5m";
          summary = "{{ .Labels.name }} failed on {{ .Labels.instance }}";
        }
        {
          # A unit that restarts by itself is rarely in the failed state when it is scraped.
          uid = "unit-restart-loop";
          title = "Unit restart loop";
          datasource = loki;
          expr = ''sum by (host, service) (count_over_time({unit="init.scope"} |= ".service: Failed with result" | pattern "<service>.service: Failed" [15m]))'';
          above = 5;
          for = "5m";
          summary = "{{ .Labels.service }} keeps failing on {{ .Labels.host }}";
        }
        {
          # earlyoom, then the kernel (no unit label).
          uid = "out-of-memory";
          title = "Out of memory";
          datasource = loki;
          expr = ''sum by (host) (count_over_time({host=~".+", unit=~"(earlyoom.service)?"} |~ "sending SIG[A-Z]+ to process|[Oo]ut of memory: Killed process" [10m]))'';
          for = "0s";
          summary = "A process was killed for memory on {{ .Labels.host }}";
        }
        {
          uid = "gpu-fault";
          title = "GPU fault";
          datasource = loki;
          expr = ''sum by (host) (count_over_time({transport="kernel"} |~ "amdgpu.*(GPU reset|GPU hang|page fault|ring .*timeout|MES failed|device lost)" [10m]))'';
          for = "0s";
          summary = "amdgpu reported a fault on {{ .Labels.host }}";
        }
        {
          uid = "disk-full";
          title = "Disk almost full";
          datasource = prometheus;
          expr = ''max by (job, device) (100 * (1 - node_filesystem_avail_bytes{fstype=~"btrfs|ext4|xfs|vfat"} / node_filesystem_size_bytes))'';
          above = 95;
          for = "15m";
          summary = "{{ .Labels.device }} on {{ .Labels.job }} is over 95% full";
        }
        {
          uid = "no-metrics";
          title = "No metrics";
          datasource = prometheus;
          expr = ''absent(up{job="systemd"} == 1)'';
          for = "5m";
          onError = "Alerting";
          summary = "Prometheus is down or collects no unit states: alerts based on it can't fire";
        }
      ] ++ map
        (host: {
          uid = "no-logs-${host}";
          title = "No logs from ${host}";
          datasource = loki;
          expr = ''absent_over_time({host="${host}"}[15m])'';
          for = "5m";
          onError = "Alerting";
          summary = "${host} has sent no logs for 15 minutes: it, alloy or loki is down";
        })
        (lib.attrNames config.fi.fleet);
    in
    {
      services.grafana.provision = {
        enable = true;
        # Same name and uid as the one created in the UI, so it takes that one over.
        datasources.settings.datasources = [{
          name = "prometheus";
          uid = prometheus;
          type = "prometheus";
          access = "proxy";
          url = "http://localhost:${toString config.services.prometheus.port}";
        }];
        alerting = {
          contactPoints.settings = {
            apiVersion = 1;
            contactPoints = [{
              orgId = 1;
              name = "ntfy";
              receivers = [{
                uid = "ntfy-alerts";
                type = "webhook";
                settings = {
                  # ntfy's built-in template turns Grafana's JSON into a title and a message.
                  url = "http://${config.services.ntfy-sh.settings.listen-http}/alerts?template=grafana";
                  httpMethod = "POST";
                  title = "{{ .CommonLabels.alertname }}";
                  message = "{{ range .Alerts.Firing }}{{ .Annotations.summary }}\n{{ end }}{{ range .Alerts.Resolved }}Resolved: {{ .Annotations.summary }}\n{{ end }}";
                };
              }];
            }];
          };
          policies.settings = {
            apiVersion = 1;
            policies = [{
              orgId = 1;
              receiver = "ntfy";
              group_by = [ "grafana_folder" "alertname" ];
              group_wait = "30s";
              group_interval = "5m";
              repeat_interval = "12h";
            }];
          };
          rules.settings = {
            apiVersion = 1;
            groups = [{
              orgId = 1;
              name = "servers";
              folder = "Servers";
              interval = "1m";
              rules = map mkRule rules;
            }];
          };
        };
      };
    };
}
