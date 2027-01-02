# Rollback and rollout order for comin, which has neither. Part of the `comin` aspect, so comin never runs without it.
# comin only tries a new system (operation "test"): the last confirmed one stays the boot default.
# - comin-guard deployed (comin's postDeploymentCommand): confirms a healthy system as the boot
#   default, switches back from an unhealthy one.
# - comin-guard watch (timer): reboots a host left on an unconfirmed system.
# - comin-guard gate (timer): comin waits for its confirmation until the servers earlier in
#   `rolloutOrder` run the same commit and are healthy.
# - bootCounting: systemd-boot drops a confirmed system that can't boot.
# How it behaves and how to test it: docs/operations.md, "Automatic deploys".
{
  flake.modules.nixos.comin = { config, lib, pkgs, hostname, ... }:
    let
      cfg = config.fi.comin-guard;

      # Login of each server that holds the shared servers' key (modules/system/user/ssh-key.n.nix).
      logins = { homelab = "mixer"; forge = "anvil"; kronos = "titan"; };
      login = name: "${logins.${name}}@${config.fi.fleet.${name}.ipv4}";
      peers = map login (lib.remove hostname (lib.attrNames config.fi.fleet));
      # The servers before this one.
      earlier = map login (lib.take (lib.lists.findFirstIndex (name: name == hostname) 0 cfg.rolloutOrder) cfg.rolloutOrder);

      configFile = pkgs.writeText "comin-guard.json" (builtins.toJSON {
        inherit (cfg) units;
        inherit peers earlier;
        internet_urls = cfg.internetUrls;
        own_login = login hostname;
        ssh_key = config.sops.secrets.ssh-key.path;
        check_timeout = cfg.checkTimeout;
        trial_timeout = cfg.trialTimeout;
      });

      # The build runs the type checker and the unit tests.
      comin-guard = pkgs.runCommand "comin-guard"
        {
          nativeBuildInputs = [ pkgs.makeWrapper pkgs.mypy ];
          meta.mainProgram = "comin-guard";
        } ''
        cp ${./comin-guard}/*.py .
        mypy --strict --cache-dir=/dev/null *.py
        ${pkgs.python3.interpreter} -m unittest

        install -D comin_guard.py $out/lib/comin_guard.py
        makeWrapper ${pkgs.python3.interpreter} $out/bin/comin-guard \
          --add-flags "-Iu $out/lib/comin_guard.py --config ${configFile}" \
          --prefix PATH : ${lib.makeBinPath [
            config.nix.package
            config.services.tailscale.package
            config.systemd.package
            config.services.comin.package
            pkgs.curl
            pkgs.openssh
            pkgs.procps
          ]}
      '';
    in
    {
      options.fi.comin-guard = {
        units = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          description = "Units that must be active for a new system to be confirmed.";
        };
        internetUrls = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ "https://github.com" "https://cache.nixos.org/nix-cache-info" ];
          description = "At least one must answer, so an outage of one site doesn't cause a rollback.";
        };
        rolloutOrder = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ "kronos" "forge" "homelab" ];
          description = "Order in which the servers take a commit. Each one before this must run comin.";
        };
        checkTimeout = lib.mkOption {
          type = lib.types.ints.positive;
          default = 300;
          description = "Seconds a new system has to become healthy before it is rolled back.";
        };
        trialTimeout = lib.mkOption {
          type = lib.types.ints.positive;
          default = 900;
          description = "Seconds an unconfirmed system or a stuck switch may last before the reboot.";
        };
      };

      config = {
        fi.comin-guard.units = [ "sshd.service" "tailscaled.service" ];

        assertions = [{
          assertion = lib.elem hostname cfg.rolloutOrder;
          message = "comin: add ${hostname} to fi.comin-guard.rolloutOrder.";
        }];

        # A commit without comin would otherwise stop it in the middle of its own switch.
        systemd.services.comin.unitConfig.X-StopOnRemoval = false;

        # Both: comin skips the first one when the system is already in the store.
        services.comin.buildConfirmer.mode = lib.mkIf (earlier != [ ]) "manual";
        services.comin.deployConfirmer.mode = lib.mkIf (earlier != [ ]) "manual";
        systemd.services.comin-guard-gate = lib.mkIf (earlier != [ ]) {
          description = "Let comin deploy what the earlier servers run";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${lib.getExe comin-guard} gate";
          };
        };
        systemd.timers.comin-guard-gate = lib.mkIf (earlier != [ ]) {
          wantedBy = [ "timers.target" ];
          timerConfig = {
            OnBootSec = "1min";
            OnUnitActiveSec = "20s";
            AccuracySec = "1s";
          };
        };

        # comin drops the output of this command: send it to the journal.
        services.comin.postDeploymentCommand = pkgs.writeShellScript "comin-guard-deployed"
          "exec ${config.systemd.package}/bin/systemd-cat -t comin-guard ${lib.getExe comin-guard} deployed";

        systemd.services.comin-guard-watch = {
          description = "Undo unfinished deploys of comin";
          # It may run the switch itself.
          restartIfChanged = false;
          unitConfig.X-StopOnRemoval = false;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${lib.getExe comin-guard} watch";
          };
        };
        systemd.timers.comin-guard-watch = {
          unitConfig.X-StopOnRemoval = false;
          wantedBy = [ "timers.target" ];
          timerConfig = {
            OnBootSec = "1min";
            OnUnitActiveSec = "1min";
            AccuracySec = "1s";
          };
        };

        # Fails on purpose while the last deploy is rejected: Grafana's "Unit failed" rule reports it.
        # Started by comin-guard, never by a target, and not during a switch.
        systemd.services.comin-guard-rejected = {
          description = "The last system deployed by comin was rejected";
          restartIfChanged = false;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${lib.getExe comin-guard} rejected";
          };
        };

        boot.loader.systemd-boot.bootCounting.enable = true;

        environment.systemPackages = [ comin-guard ];
      };
    };
}
