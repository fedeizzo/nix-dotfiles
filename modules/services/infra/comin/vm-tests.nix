# VM tests of the rollback guard (rollback-guard.n.nix): a real switch, boot loader, SSH and reboot,
# which the unit tests in comin-guard/ fake. comin runs only in `rollout`: the others do its part.
# They need KVM. How to run them: docs/operations.md, "Automatic deploys".
{ inputs, self, lib, ... }:

{
  perSystem = { pkgs, system, ... }:
    let
      # Public test key from nixpkgs.
      keys = import "${inputs.nixpkgs}/nixos/tests/ssh-keys.nix" pkgs;

      # The server that checks whether kronos can be reached.
      forge = {
        services.openssh.enable = true;
        users.users.anvil = {
          isNormalUser = true;
          openssh.authorizedKeys.keys = [ keys.snakeOilEd25519PublicKey ];
        };
        systemd.tmpfiles.rules = [
          "d /home/anvil/.ssh 0700 anvil users"
          "C /home/anvil/.ssh/id_ed25519 0600 anvil users - ${keys.snakeOilEd25519PrivateKey}"
        ];
      };

      kronos = { config, pkgs, ... }: {
        imports = with self.modules.nixos; [ comin fi-services ];

        options = {
          fi.fleet = lib.mkOption { type = lib.types.attrs; };
          sops.secrets = lib.mkOption { type = lib.types.attrs; };
        };

        config = {
          # Addresses the test driver gives the nodes, in alphabetical order.
          fi.fleet = {
            forge.ipv4 = "192.168.1.1";
            kronos.ipv4 = "192.168.1.2";
          };
          sops.secrets.ssh-key.path = "/etc/test-key";
          environment.etc.test-key = {
            source = keys.snakeOilEd25519PrivateKey;
            mode = "0600";
          };

          services.comin.enable = lib.mkOverride 40 false;
          # Answers `comin status --json`.
          services.comin.package = lib.mkOverride 40 (pkgs.writeShellScriptBin "comin" "cat /run/comin-status.json");
          environment.etc.comin-hook.source = config.services.comin.postDeploymentCommand;
          fi.comin-guard = {
            units = [ "nginx.service" ];
            internetUrls = [ "http://localhost" ];
            checkTimeout = 45;
            trialTimeout = 20;
          };

          services.openssh.enable = true;
          users.users.titan = {
            isNormalUser = true;
            openssh.authorizedKeys.keys = [ keys.snakeOilEd25519PublicKey ];
          };
          # Stands in for the internet.
          services.nginx = {
            enable = true;
            virtualHosts.localhost.locations."/".return = "200 ok";
          };
          # Stands in for a connected tailnet.
          services.tailscale.package = pkgs.writeShellScriptBin "tailscale" ''
            echo '{"BackendState": "Running", "Self": {"Online": true}}'
          '';
          systemd.services.tailscaled = {
            wantedBy = [ "multi-user.target" ];
            serviceConfig.ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
          };

          virtualisation = {
            useBootLoader = true;
            useEFIBoot = true;
            diskSize = 8192;
          };
          boot.loader.systemd-boot.enable = true;
          boot.loader.timeout = lib.mkForce 1;

          # The systems to deploy.
          specialisation = {
            healthy.configuration.environment.etc.marker.text = "healthy";
            lockout.configuration = {
              networking.firewall.allowedTCPPorts = lib.mkForce [ ];
              services.openssh.openFirewall = false;
            };
            no-login.configuration.users.users.titan.openssh.authorizedKeys.keys = lib.mkForce [ ];
            crash.configuration.systemd.services.bad = {
              wantedBy = [ "multi-user.target" ];
              script = "sleep 4; exit 1";
            };
            crash-loop.configuration.systemd.services.loop = {
              wantedBy = [ "multi-user.target" ];
              script = "exit 1";
              serviceConfig = { Restart = "always"; RestartSec = 8; };
            };
          };
        };
      };

      setup = ''
        import json
        import shlex

        forge.start()
        kronos.start(allow_reboot=True)
        forge.wait_for_unit("sshd.service")
        kronos.wait_for_unit("multi-user.target")
        kronos.wait_for_unit("nginx.service")
        kronos.succeed("mkdir -p /var/lib/comin")
        # Records the units that had already failed.
        kronos.succeed("systemctl start comin-guard-watch.service")


        def current():
            return kronos.succeed("readlink -f /run/current-system").strip()


        def confirmed():
            return kronos.succeed("comin-guard status | sed -n 's/^confirmed: //p'").strip()


        def rejected():
            return kronos.succeed("cat /var/lib/comin-guard/rejected")


        def reported():
            return kronos.execute("systemctl is-failed comin-guard-rejected.service")[0] == 0


        def built(name):
            path = kronos.succeed(f"readlink -f {old}/specialisation/{name}").strip()
            git = {"selected_commit_id": "abc", "selected_branch_is_testing": False}
            generation = {"uuid": "1", "out_path": path, "source": {"git": git}}
            store = json.dumps({"generations": [generation], "deployments": []})
            status = json.dumps({"builder": {"generation": generation}})
            kronos.succeed(f"echo {shlex.quote(store)} > /var/lib/comin/store.json")
            kronos.succeed(f"echo {shlex.quote(status)} > /run/comin-status.json")
            return path


        def activate(name):
            """What comin does before it runs the hook."""
            path = built(name)
            code, _ = kronos.execute(f"{path}/bin/switch-to-configuration test >&2")
            return path, code


        def run_hook(code):
            env = "COMIN_GENERATION=1 COMIN_STATUS=done"
            if code != 0:
                env = f"COMIN_GENERATION=1 COMIN_STATUS=failed COMIN_ERROR_MSG='fails with exit status {code}'"
            kronos.succeed(f"{env} /etc/comin-hook")


        old = current()
        assert confirmed() == old
      '';

      cases = {
        healthy = ''
          new, status = activate("healthy")
          run_hook(status)
          assert current() == confirmed() == new
          # The next server reads this, as an ordinary user.
          report = kronos.succeed("su titan -c 'cat /run/comin-guard/report.json'")
          assert json.loads(report) == {"commit": "abc", "settled": True}

          # It is the boot default, and its first boot marks the entry as good.
          kronos.shutdown()
          kronos.start(allow_reboot=True)
          kronos.wait_for_unit("multi-user.target")
          assert current() == new
          kronos.wait_for_unit("systemd-bless-boot.service")
        '';

        lockout = ''
          _, status = activate("lockout")
          forge.fail("ssh-keyscan -T 5 192.168.1.2 | grep ssh-ed25519")
          run_hook(status)
          assert current() == confirmed() == old
          assert "no other server can log in" in rejected()
          assert reported()
          forge.succeed("ssh-keyscan -T 5 192.168.1.2 | grep ssh-ed25519")
        '';

        # Port 22 answers, but nobody can log in.
        no-login = ''
          _, status = activate("no-login")
          forge.succeed("ssh-keyscan -T 5 192.168.1.2 | grep ssh-ed25519")
          run_hook(status)
          assert current() == confirmed() == old
          assert "no other server can log in" in rejected()
        '';

        crash = ''
          _, status = activate("crash")
          run_hook(status)
          assert current() == confirmed() == old
          assert "newly failed units: bad.service" in rejected()
        '';

        # The service restarts forever, so systemd never calls it failed.
        crash-loop = ''
          _, status = activate("crash-loop")
          run_hook(status)
          assert current() == confirmed() == old
          assert "newly failed units: loop.service" in rejected()
        '';

        # comin died after the switch had stopped services, before it changed the current system.
        interrupted = ''
          path = built("healthy")
          git = {"selected_commit_id": "abc", "selected_branch_is_testing": False}
          deployment = {
              "uuid": "1",
              "created_at": "2027-01-01T10:00:00Z",
              "status": "running",
              "generation": {"uuid": "1", "out_path": path, "source": {"git": git}},
          }
          store = json.dumps({"generations": [], "deployments": [deployment]})
          kronos.succeed(f"echo {shlex.quote(store)} > /var/lib/comin/store.json")
          status = json.dumps({"builder": {"generation": None}, "deployer": {"is_deploying": False}})
          kronos.succeed(f"echo {shlex.quote(status)} > /run/comin-status.json")
          boot_id = kronos.succeed("cat /proc/sys/kernel/random/boot_id")
          kronos.succeed("systemctl stop nginx.service")
          kronos.wait_until_succeeds("systemctl is-failed comin-guard-rejected.service", timeout=120)
          kronos.succeed("systemctl is-active nginx.service")
          assert "comin stopped during the switch" in rejected()
          assert current() == confirmed() == old
          assert kronos.succeed("cat /proc/sys/kernel/random/boot_id") == boot_id
        '';

        # comin activates nothing when NixOS forbids a live switch.
        needs-reboot = ''
          built("healthy")
          run_hook(0)
          assert current() == confirmed() == old
          assert "needs a reboot" in rejected()
          assert reported()
        '';

        # The hook never runs, so only the timer can save the host.
        hang = ''
          new, _ = activate("healthy")
          assert current() == new
          boot_id = kronos.succeed("cat /proc/sys/kernel/random/boot_id")
          kronos.wait_for_console_text("reboot: Restarting system")
          kronos.connected = False
          kronos.connect()
          kronos.wait_for_unit("multi-user.target")
          assert kronos.succeed("cat /proc/sys/kernel/random/boot_id") != boot_id
          assert current() == confirmed() == old
          assert "not confirmed within" in rejected()
        '';
      };

      # The real comin, on a flake whose system builds without nixpkgs but can't be activated.
      # forge comes first here, and the test writes its report.
      rolloutKronos = { pkgs, ... }: {
        imports = [ kronos ];
        services.comin = {
          enable = lib.mkOverride 30 true;
          package = lib.mkOverride 30 inputs.comin.packages.x86_64-linux.comin;
          remotes = lib.mkForce [{
            name = "origin";
            url = "/srv/repo";
            branches.main.operation = "test";
            poller.period = 1;
          }];
        };
        fi.comin-guard.rolloutOrder = [ "forge" "kronos" ];
        nix.settings.substituters = lib.mkForce [ ];
        environment.systemPackages = [ pkgs.git ];
        environment.etc."flake.nix".text = ''
          {
            outputs = _: {
              nixosConfigurations.kronos.config = {
                services.comin.machineId = null;
                system.build.toplevel = derivation {
                  name = "system-VERSION";
                  system = "x86_64-linux";
                  builder = "/bin/sh";
                  args = [ "-c" "echo > $out" ];
                };
              };
            };
          }
        '';
      };

      rolloutScript = ''
        def push(version):
            kronos.succeed(
                f"cd /srv/repo && sed s/VERSION/{version}/ /etc/flake.nix > flake.nix && git add . "
                f"&& git -c user.name=t -c user.email=t@t commit -qm {version}"
            )
            return kronos.succeed("git -C /srv/repo rev-parse HEAD").strip()


        def report(commit, settled):
            text = json.dumps({"commit": commit, "settled": settled})
            forge.succeed(f"mkdir -p /run/comin-guard; echo {shlex.quote(text)} > /run/comin-guard/report.json")


        def gate():
            return kronos.succeed("comin-guard gate")


        def waits(commit):
            kronos.wait_until_succeeds(f"comin-guard gate | grep '{commit} waits'", timeout=40)


        # The test runs it instead.
        kronos.succeed("systemctl stop comin-guard-gate.timer")
        for unit in ("comin.service", "comin-guard-watch.service", "comin-guard-watch.timer"):
            kronos.succeed(f"grep X-StopOnRemoval=false /etc/systemd/system/{unit}")
        kronos.succeed("git init -q -b main /srv/repo")
        first = push("one")
        kronos.succeed("systemctl restart comin.service")
        waits(first)
        report(first, False)
        assert "may be deployed" not in gate()

        # A newer commit replaces the waiting one.
        second = push("two")
        waits(second)
        report(first, True)
        assert "may be deployed" not in gate()
        kronos.fail("ls -d /nix/store/*-system-two")

        report(second, True)
        assert f"{second} may be deployed" in gate()
        kronos.wait_until_succeeds("ls -d /nix/store/*-system-two", timeout=60)
        kronos.fail("ls -d /nix/store/*-system-one")

        # comin then deploys it and runs the real hook, which undoes the failed activation.
        kronos.wait_until_succeeds("systemctl is-failed comin-guard-rejected.service", timeout=120)
        rejection = json.loads(rejected())
        assert rejection["commit"] == second and "activation failed" in rejection["reason"], rejection
        assert current() == confirmed() == old
        unsettled = json.dumps({"commit": second, "settled": False})
        kronos.wait_until_succeeds(f"grep -F {shlex.quote(unsettled)} /run/comin-guard/report.json", timeout=70)
      '';

      mkTest = name: kronosNode: script: lib.nameValuePair "comin-guard-${name}" (pkgs.testers.runNixOSTest {
        name = "comin-guard-${name}";
        node.specialArgs = { inherit inputs; hostname = "kronos"; };
        nodes = { inherit forge; kronos = kronosNode; };
        testScript = setup + script;
      });
    in
    {
      checks = lib.mkIf (system == "x86_64-linux") (lib.listToAttrs (
        lib.mapAttrsToList (name: mkTest name kronos) cases
        ++ [ (mkTest "rollout" rolloutKronos rolloutScript) ]
      ));
    };
}
