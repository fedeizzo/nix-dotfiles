# Ships the systemd journal of a server to Loki on homelab (./loki.n.nix), over the tailnet.
# Labels: host, unit, level, transport. Keep them few and bounded: each combination is a
# separate Loki stream.
{
  flake.modules.nixos.journal-shipper = { config, lib, hostname, ... }:
    let
      lokiHost = if hostname == "homelab" then "127.0.0.1" else config.fi.fleet.homelab.ipv4;
    in
    {
      services.alloy = {
        enable = true;
        extraFlags = [ "--disable-reporting" ];
      };

      environment.etc."alloy/config.alloy".text = ''
        loki.relabel "journal" {
          forward_to = []

          rule {
            source_labels = ["__journal__systemd_unit"]
            target_label  = "unit"
          }
          // Units of a user manager (user@1000.service) get their own name.
          rule {
            source_labels = ["__journal__systemd_user_unit"]
            regex         = "(.+)"
            target_label  = "unit"
          }
          // Numbered or random names would create a stream each.
          rule {
            source_labels = ["unit"]
            regex         = "(session|run)-.+\\.(scope|service)"
            replacement   = "$1.$2"
            target_label  = "unit"
          }
          rule {
            source_labels = ["__journal_priority_keyword"]
            target_label  = "level"
          }
          rule {
            source_labels = ["__journal__transport"]
            target_label  = "transport"
          }
        }

        loki.source.journal "journal" {
          max_age       = "24h"
          // Every transport but audit: kernel audit records are over 99% of the journal (about
          // 1.3 million an hour on forge). Filtering here skips them without reading them.
          matches       = "_TRANSPORT=journal _TRANSPORT=stdout _TRANSPORT=syslog _TRANSPORT=kernel _TRANSPORT=driver"
          labels        = { host = "${hostname}" }
          relabel_rules = loki.relabel.journal.rules
          forward_to    = [loki.write.homelab.receiver]
        }

        loki.write "homelab" {
          endpoint {
            url = "http://${lokiHost}:3100/loki/api/v1/push"
            // 0 = retry forever: logs wait in the journal while homelab is down.
            max_backoff_retries = 0
          }
        }
      '';

      # A static user instead of DynamicUser, so the state (the journal position) can be
      # persisted at a plain path. Without it every boot would send the last 24 h again.
      users.users.alloy = { isSystemUser = true; group = "alloy"; };
      users.groups.alloy = { };
      systemd.services.alloy.serviceConfig = {
        DynamicUser = lib.mkForce false;
        User = "alloy";
        Group = "alloy";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
      };
      environment.persistence."/persist".directories = [
        { directory = "/var/lib/alloy"; user = "alloy"; group = "alloy"; mode = "0700"; }
      ];
    };
}
