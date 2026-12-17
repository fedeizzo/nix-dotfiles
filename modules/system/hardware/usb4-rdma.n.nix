{
  # RDMA (ibverbs) over the two USB4 cables between homelab and forge.
  # Stripes each QP across the four USB4 DMA rails (two per cable).
  #
  # Accepted risk: donnerkeule is a research driver, "not hardened for production or
  # untrusted peers". With iommu=pt (strix-halo.n.nix, needed for the NPU) the NHIs are
  # identity-mapped, so the IOMMU does not contain their DMA: a driver bug triggered
  # from the peer can corrupt this host's memory, and a peer reboot runs this host's
  # kernel through XDomain unplug/replug. Both hosts trust each other.
  #
  # gufo-org's fork: neuhaus + LostVector's CI/descriptor tools, runtime-tunable DMA-BUF
  # poll and retry sleeps, cable identity in node_desc, thunderbolt patch 0004
  # (docs/GUFO_FORK.md).
  flake-file.inputs.donnerkeule = {
    url = "github:gufo-org/donnerkeule";
    inputs.nixpkgs.follows = "nixpkgs";
  };

  flake.modules.nixos.usb4-rdma = { inputs, lib, config, pkgs, ... }:
    let
      cfg = config.fi.usb4-rdma;
      ringfix = "${inputs.donnerkeule}/tools/thunderbolt-ringfix/patches";
      kernel = config.boot.kernelPackages.kernel;
      kmodigest = pkgs.buildPackages.kmodigest;

      # node_exporter's textfile collector reads the usb4_* metrics from here.
      metricsDir = "/run/prometheus-node-exporter-textfile";

      # AMD's "USB4 H2H Enhancement": lifts a ~10 Gb/s cap per USB4 DMA path (about
      # 40-46 -> 65-70 Gb/s ib_write_bw here). Off in these BIOSes; bos_usb4h2h.ko sends
      # it to the SMU at runtime (upstream tools/usb4-h2h/README.md, "The risk"), early in
      # boot, before the thunderbolt driver takes the routers (h2h-boot.sh). Built
      # against the running kernel and loaded from its store path: it is never in the
      # module tree, so nothing loads it by accident.
      h2hSrc = "${inputs.donnerkeule}/tools/usb4-h2h";
      h2hModule = pkgs.stdenv.mkDerivation {
        pname = "bos-usb4h2h";
        version = "1.0-${kernel.modDirVersion}";
        src = h2hSrc;
        nativeBuildInputs = kernel.moduleBuildDependencies ++ [ kmodigest ];
        buildPhase = ''
          runHook preBuild
          make -C ${kernel.dev}/lib/modules/${kernel.modDirVersion}/build M="$PWD" modules
          runHook postBuild
        '';
        installPhase = ''
          install -D -m 0644 bos_usb4h2h.ko $out/lib/bos_usb4h2h.ko
          kmodigest $out/lib/bos_usb4h2h.ko
        '';
        dontStrip = true;
      };
      # Board and BIOS versions ("board_name|bios_version" from /sys/class/dmi/id) on
      # which the SMU message and the AXB35-02 router instances were verified. After a
      # BIOS update the service refuses to run until the new version is added here.
      h2hVerified = [
        "FRANMFCP06|03.05" # homelab, Framework Desktop
        "GMKtec|EVO-X2 1.12" # forge, GMKtec EVO-X2 (Sixunited AXB35-02)
      ];
      # Written before the SMU message, removed once the attempt finishes. Left behind
      # by a hang: the next boot skips H2H (see h2h-boot.sh).
      h2hMarker = "/persist/var/lib/usb4-h2h/attempt";

      # Upstream's usb4-h2h.sh is not installed: its apply rmmods thunderbolt with the
      # peers connected, which on Linux 7.3 leaves their XDomains registered on a bus whose
      # module is gone (and on homelab the USB-C stack holds thunderbolt).

      h2hBoot = pkgs.writeShellApplication {
        name = "usb4-h2h-boot";
        runtimeInputs = with pkgs; [ kmod systemd util-linux gnugrep gnused coreutils ];
        text = ''
          ko=${h2hModule}/lib/bos_usb4h2h.ko
          verified=${lib.escapeShellArg (lib.concatStringsSep "\n" h2hVerified)}
          marker=${h2hMarker}
          metrics_dir=${metricsDir}
        '' + builtins.readFile ./usb4-rdma/h2h-boot.sh;
      };

      # Resets the router of a cable that has had no link for minutes (link-kick.sh).
      linkKick = pkgs.writeShellApplication {
        name = "usb4-link-kick";
        runtimeInputs = with pkgs; [ gnugrep coreutils ];
        text = ''
          state_dir=/run/usb4-link-kick
        '' + builtins.readFile ./usb4-rdma/link-kick.sh;
      };

      # Read-only: each cable's partner, lane speed and lanes, stale XDomains, port link
      # state, and this boot's usb4-h2h / usb4-link-kick lines. Never touches a router.
      usb4Status = pkgs.writeShellApplication {
        name = "usb4-status";
        runtimeInputs = with pkgs; [ systemd gnugrep coreutils ];
        text = ''
          for p in /sys/bus/thunderbolt/devices/[0-9]-[1-9]; do
            if [ -L "$p" ] && [ ! -e "$p" ]; then
              echo "$(basename "$p"): STALE XDomain (reboot this host)"
              continue
            fi
            [ -e "$p/rx_speed" ] || continue
            echo "$(basename "$p"): $(cat "$p/device_name" 2>/dev/null || echo '?')" \
              "rx $(cat "$p/rx_speed") x$(cat "$p/rx_lanes"), tx $(cat "$p/tx_speed") x$(cat "$p/tx_lanes")"
          done
          for f in /sys/bus/thunderbolt/devices/[0-9]-0/usb4_port*/link; do
            [ -e "$f" ] || continue
            echo "$(basename "$(dirname "$(dirname "$f")")")/$(basename "$(dirname "$f")"): link $(timeout 5 cat "$f" || echo '?')"
          done
          journalctl -b -u usb4-h2h -u usb4-link-kick --no-pager -o cat | grep -E '^(usb4-|bos_usb4h2h)' || true
        '';
      };

      # Live DMA-BUF tuning and tbv_perf tracing for the TP=2 A/B runs, without a module
      # reload: the parameters are writable at runtime (gufo-org/donnerkeule docs/GUFO_FORK.md).
      # Set the same values on both hosts. Allowed without a password to the server users
      # (doas rule below): only these three parameters and the tbv_perf event, range-checked.
      # Not on PATH: doas matches a rule's cmd literally, so users run it through the
      # tbv-tune wrapper below, which passes doas this exact store path.
      tbvTuneRoot = pkgs.writeShellApplication {
        name = "tbv-tune";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          p=/sys/module/thunderbolt_ibverbs/parameters
          t=/sys/kernel/tracing/events/thunderbolt_ibverbs/tbv_perf/enable
          # in_range VALUE MIN MAX
          in_range() { [ "$1" -ge "$2" ] && [ "$1" -le "$3" ]; }
          case "''${1:-}" in
            show)
              for k in dmabuf_poll_us dmabuf_status_retry_us dmabuf_busy_retry_us; do
                echo "$k=$(cat "$p/$k")"
              done
              echo "tbv_perf=$(cat "$t")" ;;
            poll|status|busy)
              v=''${2:?value}
              [[ $v =~ ^[0-9]+$ ]] || { echo "not a number" >&2; exit 2; }
              case $1 in
                poll)
                  k=dmabuf_poll_us
                  if [ "$v" -ne 0 ] && ! in_range "$v" 10 10000; then
                    echo "poll: 0 or 10..10000" >&2; exit 2
                  fi ;;
                status)
                  k=dmabuf_status_retry_us
                  in_range "$v" 1 10000 || { echo "status: 1..10000" >&2; exit 2; } ;;
                busy)
                  k=dmabuf_busy_retry_us
                  in_range "$v" 1 100000 || { echo "busy: 1..100000" >&2; exit 2; } ;;
              esac
              echo "$v" > "$p/$k" ;;
            trace-on)  echo 1 > "$t" ;;
            trace-off) echo 0 > "$t" ;;
            trace-read) timeout "''${2:-30}" cat /sys/kernel/tracing/trace_pipe || [ $? -eq 124 ] ;;
            *) echo "usage: tbv-tune show|poll N|status N|busy N|trace-on|trace-off|trace-read [secs]" >&2; exit 2 ;;
          esac
        '';
      };

      tbvTune = pkgs.writeShellApplication {
        name = "tbv-tune";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          if [ "$(id -u)" -eq 0 ]; then
            exec ${tbvTuneRoot}/bin/tbv-tune "$@"
          fi
          exec ${config.security.wrapperDir}/doas ${tbvTuneRoot}/bin/tbv-tune "$@"
        '';
      };

      # Recover a link whose rails the driver stopped ("rail ... stopped after a data error
      # or abort; recreate the connection"): reload thunderbolt_ibverbs on this host. Run it
      # on both hosts, no TP process may hold an RDMA device. Loads the module of the
      # current system (after a switch, modprobe would still load the booted one), with the
      # modprobe.d options. Allowed without a password (doas rule below), same pattern as
      # tbv-tune.
      tbvResetRoot = pkgs.writeShellApplication {
        name = "tbv-reset";
        runtimeInputs = with pkgs; [ coreutils findutils gnugrep gawk kmod ];
        text = ''
          mod=thunderbolt_ibverbs
          ko=/run/current-system/kernel-modules/lib/modules/$(uname -r)/extra/$mod.ko
          users=$(find /proc/[0-9]*/fd -lname '/dev/infiniband/*' 2>/dev/null \
            | cut -d/ -f3 | sort -u | tr '\n' ' ')
          if [ -n "$users" ]; then
            echo "RDMA devices in use by pid(s): $users- stop them first" >&2
            for p in $users; do echo "  $p $(tr '\0' ' ' < "/proc/$p/cmdline" | cut -c1-120)" >&2; done
            exit 1
          fi
          modprobe -a ib_core thunderbolt configfs
          if grep -q "^$mod " /proc/modules; then
            echo "unloading $mod (srcversion $(cat /sys/module/$mod/srcversion))"
            rmmod "$mod"
          fi
          opts=$(modprobe -c | awk -v m="$mod" '$1 == "options" && $2 == m { $1 = ""; $2 = ""; print }')
          if [ -e "$ko" ]; then
            echo "loading $(readlink -f "$ko")"
            # shellcheck disable=SC2086
            insmod "$ko" $opts
          else
            modprobe "$mod"
          fi
          echo "loaded srcversion $(cat /sys/module/$mod/srcversion)"
          for _ in $(seq 1 30); do
            # No device yet: grep fails, which set -e/pipefail must not turn into an exit.
            n=$( (grep -l ACTIVE /sys/class/infiniband/usb4_rdma*/ports/1/state 2>/dev/null || true) | wc -l)
            [ "$n" -gt 0 ] && break
            sleep 1
          done
          if [ "''${n:-0}" -eq 0 ]; then
            echo "no ACTIVE usb4_rdma device after 30 s (run tbv-reset on the peer too)" >&2
            exit 3
          fi
          for i in /sys/class/infiniband/usb4_rdma*; do
            echo "$(basename "$i") $(cat "$i/node_desc") $(cat "$i/ports/1/state")"
          done
        '';
      };

      tbvReset = pkgs.writeShellApplication {
        name = "tbv-reset";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          if [ "$(id -u)" -eq 0 ]; then
            exec ${tbvResetRoot}/bin/tbv-reset
          fi
          exec ${config.security.wrapperDir}/doas ${tbvResetRoot}/bin/tbv-reset
        '';
      };

      linkMetrics = pkgs.writeShellApplication {
        name = "usb4-link-metrics";
        runtimeInputs = with pkgs; [ gnugrep coreutils ];
        text = ''
          metrics_dir=${metricsDir}
        '' + builtins.readFile ./usb4-rdma/link-metrics.sh;
      };
    in
    {
      imports = [ inputs.donnerkeule.nixosModules.default ];

      # The tbv0 address only fills the RoCE GID table: peers exchange GIDs over the
      # normal network, so it must be unique but is never dialled (tbv0 is a dummy
      # netdev, unreachable from the peer).
      options.fi.usb4-rdma.address = lib.mkOption {
        type = lib.types.str;
        example = "192.168.240.1/24";
        description = "IPv4 address (CIDR) of the tbv0 dummy netdev used for RoCE GID addressing. Must differ on each peer.";
      };

      options.fi.usb4-rdma.linkKick = lib.mkEnableOption ''
        the usb4-link-kick timer, which resets a USB4 router whose cable has had no link
        for minutes (both hosts rebooted together). Enable it on one host of the pair only'';

      options.fi.usb4-rdma.profiling = lib.mkEnableOption ''
        the thunderbolt_ibverbs profiling build (TBV_PROFILING=1): the tbv_perf_wire
        tracepoints (status_retry_sleep, prepare_retry_sleep, rnr_credit_wait, ...) used
        to profile the exchange tail. Off in normal use'';

      options.fi.usb4-rdma.devParams = lib.mkEnableOption ''
        the thunderbolt_ibverbs development/tuning module parameters (TBV_DEV_PARAMS=1):
        dmabuf_poll_control, nhi_interrupt_throttle_ns, native_tx_max_inflight,
        dmabuf_post_burst, ... Their defaults are unchanged: nothing differs until one
        is set in moduleOptions. dmabuf_poll_us, dmabuf_status_retry_us and
        dmabuf_busy_retry_us need no devParams and are writable at runtime
        (/sys/module/thunderbolt_ibverbs/parameters)'';

      options.fi.usb4-rdma.moduleOptions = lib.mkOption {
        type = with lib.types; attrsOf (oneOf [ bool int str ]);
        default = { };
        example = { dmabuf_poll_us = 25; };
        description = ''
          Extra thunderbolt_ibverbs module parameters, added to modprobe.d. They apply at
          the next boot: the module is never reloaded on switch (never rmmod
          thunderbolt_ibverbs on Linux 7.3). Development parameters need devParams.
        '';
      };

      options.fi.usb4-rdma.h2h = {
        enable = lib.mkEnableOption ''
          AMD's USB4 H2H Enhancement, applied at every boot by the usb4-h2h service before
          the thunderbolt driver loads. It talks to the SMU through the BIOS mailbox: a
          wrong message can hang the machine until the watchdog resets it. Off: the links
          run at about 40-46 Gb/s and thunderbolt loads from the initrd as usual'';
      };

      config = {
        hardware.thunderbolt-ibverbs = {
          enable = true;
          # thunderbolt_net takes a DMA ring per controller: without it the driver
          # gets all four rails, at the cost of the thunderbolt0/1 IP interfaces.
          blacklist.enable = true;
          config = { roce_netdev = "tbv0"; } // cfg.moduleOptions;
          # nixpkgs gives every module a kmodigest certificate (<module>.ko.cer), which
          # kernel module aggregation concatenates into modules.cer. Upstream's package
          # installs the .ko by hand, so it has none: sign it here. No profiling build:
          # its tracepoints only serve performance analysis (fi.usb4-rdma.profiling).
          packageFor = kernelPackages:
            (kernelPackages.callPackage "${inputs.donnerkeule}/nix/module.nix" {
              source = inputs.donnerkeule.outPath;
              enableProfiling = cfg.profiling;
            }).overrideAttrs (old: {
              # The Makefiles take TBV_DEV_PARAMS ?= 0 from the environment.
              env = (old.env or { }) // lib.optionalAttrs cfg.devParams { TBV_DEV_PARAMS = "1"; };
              nativeBuildInputs = old.nativeBuildInputs ++ [ kmodigest ];
              postInstall = (old.postInstall or "") + ''
                kmodigest "$out/lib/modules/${kernelPackages.kernel.modDirVersion}/extra/thunderbolt_ibverbs.ko"
              '';
            });

          # Boot-time check (thunderbolt-ibverbs-check.service, read-only debugfs): verbs
          # registered and all four rails data_ready. Links train some seconds after the
          # module loads (later still after usb4-h2h), hence the longer wait. It cannot
          # see a wedged data path whose rails still report ready: only traffic does.
          check = {
            enable = true;
            timeoutSeconds = 90;
            minReadyRails = 4;
          };
        };

        # Fixes for the in-tree thunderbolt driver on AMD NHIs, not in mainline yet:
        # ~75 ms ring stalls, an XDomain use-after-free and stale XDomains after a
        # domain removal. They force a local kernel
        # build. Drop them once the running kernel contains them (the build fails then).
        boot.kernelPatches = map (name: {
          inherit name;
          patch = "${ringfix}/${name}.patch";
        }) [
          "0001-thunderbolt-Do-not-match-XDomain-responses"
          "0002-thunderbolt-Flush-the-ring-interrupt-status-clear"
          "0003-thunderbolt-Clear-the-ring-interrupt-status-in-ring_work"
          # Unloading thunderbolt with peers connected no longer leaves stale XDomains.
          # The other reasons not to rmmod it on Linux 7.3 still hold (herdr-nodes skill).
          "0004-thunderbolt-Unregister-unplugged-XDomains-before-removing-the-domain"
        ];

        # ib_write_bw, ib_send_lat, ...: built against the usb4_rdma libibverbs provider.
        environment.systemPackages = [
          inputs.donnerkeule.packages.${pkgs.stdenv.hostPlatform.system}.perftest
          usb4Status
          tbvTune
          tbvReset
        ];

        security.doas.extraRules = [
          { users = [ "mixer" "anvil" ]; noPass = true; cmd = "${tbvTuneRoot}/bin/tbv-tune"; }
          { users = [ "mixer" "anvil" ]; noPass = true; cmd = "${tbvResetRoot}/bin/tbv-reset"; }
        ];

        # H2H goes to the routers before the thunderbolt driver takes them, so no XDomain,
        # ring or thunderbolt_ibverbs rail exists on this host while they reset. The
        # blacklist keeps udev from loading thunderbolt, in the initrd too (the systemd
        # initrd copies modprobe.d/nixos.conf); usb4-h2h loads it when done. If usb4-h2h is
        # masked, thunderbolt_ibverbs (boot.kernelModules, donnerkeule module) and typec
        # (homelab) pull it in as a dependency; systemd-modules-load would skip thunderbolt
        # by name (it applies the blacklist).
        boot.blacklistedKernelModules = lib.mkIf cfg.h2h.enable [ "thunderbolt" ];
        # Same, on the kernel command line: kmod honours it in the initrd and in stage 2
        # whatever modprobe.d the initrd carries (thunderbolt is in the initrd through
        # strix-halo.n.nix availableKernelModules). Explicit `modprobe thunderbolt` and
        # modules that depend on it still load it.
        boot.kernelParams = lib.mkIf cfg.h2h.enable [ "modprobe.blacklist=thunderbolt" ];
        # The SP5100 TCO watchdog from the initrd on: systemd arms it (RuntimeWatchdogSec,
        # server.n.nix) as soon as stage 2 starts, so an SMU hang in usb4-h2h resets the
        # board. Loaded by udev, it would only come after usb4-h2h.
        boot.initrd.kernelModules = lib.mkIf cfg.h2h.enable [ "sp5100_tco" ];

        systemd.services.usb4-h2h = lib.mkIf cfg.h2h.enable {
          description = "AMD USB4 H2H Enhancement (lifts the ~10 Gb/s cap per USB4 DMA path)";
          wantedBy = [ "sysinit.target" ];
          # Ahead of everything that loads thunderbolt: systemd-modules-load (thunderbolt,
          # thunderbolt_ibverbs) and the udev coldplug (NHIs, typec).
          before = [
            "sysinit.target"
            "systemd-modules-load.service"
            "systemd-udev-trigger.service"
            "shutdown.target"
          ];
          after = [ "systemd-journald.socket" ];
          conflicts = [ "shutdown.target" ];
          # Boot only. A deploy never restarts or stops it; it does start sysinit.target,
          # which pulls this unit in again when it is inactive, and that start does
          # nothing (once per boot, and only while the system is booting: h2h-boot.sh).
          # Reboot to apply H2H again.
          restartIfChanged = false;
          unitConfig = {
            DefaultDependencies = false;
            X-OnlyManualStart = true;
          };
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            ExecStart = lib.getExe h2hBoot;
            # About 1 s: the SMU message and two ACPI resets, no wait for the links. Boot
            # waits for it (sysinit.target).
            TimeoutStartSec = "60s";
          };
        };

        # Keep the NHIs and the host routers out of runtime suspend, or a link may never
        # train (upstream usb4-h2h.sh awake()). "bind": the driver allows runtime PM when
        # it probes an NHI (nhi.c pm_runtime_allow()).
        services.udev.extraRules = ''
          ACTION=="add|bind", SUBSYSTEM=="pci", ATTR{vendor}=="0x1022", ATTR{device}=="0x158d|0x158e", ATTR{power/control}="on"
          ACTION=="add", SUBSYSTEM=="thunderbolt", KERNEL=="[0-9]-0", ATTR{power/control}="on"
        '';

        # A cable can stay down when both hosts reset their routers at nearly the same
        # time (both rebooting). Once a cable has had no XDomain for 4 min, 5 min or more
        # after boot, reset that router alone; at most 3 times per boot (link-kick.sh). On
        # one host only (fi.usb4-rdma.linkKick), so both never kick together. A deploy
        # starts the timer, whose first run only records the state.
        systemd.services.usb4-link-kick = lib.mkIf cfg.linkKick {
          description = "Reset a USB4 router whose cable has had no link for minutes";
          restartIfChanged = false;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = lib.getExe linkKick;
            TimeoutSec = "60s";
          };
        };
        systemd.timers.usb4-link-kick = lib.mkIf cfg.linkKick {
          wantedBy = [ "timers.target" ];
          timerConfig = {
            OnBootSec = "5min";
            OnUnitInactiveSec = "1min";
          };
        };

        # Link speed, lanes and ready rails for Prometheus, every 30 s.
        # infiniband off: it queries the port state through thunderbolt_ibverbs, which
        # hangs node_exporter in the kernel (unkillable) whenever the driver is wedged.
        services.prometheus.exporters.node = {
          enabledCollectors = [ "textfile" ];
          disabledCollectors = [ "infiniband" ];
          extraFlags = [ "--collector.textfile.directory=${metricsDir}" ];
        };
        systemd.tmpfiles.rules = [ "d ${metricsDir} 0755 root root -" ];
        systemd.services.usb4-link-metrics = {
          description = "USB4 link and RDMA rail metrics for node_exporter";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = lib.getExe linkMetrics;
            TimeoutSec = "20s";
          };
        };
        systemd.timers.usb4-link-metrics = {
          wantedBy = [ "timers.target" ];
          timerConfig = {
            OnBootSec = "1min";
            OnUnitActiveSec = "30s";
          };
        };

        # QP/GID exchange before RDMA traffic starts: perftest's default port (18515)
        # and gufo's --tp-bootstrap-port/--tp-control-port (18515/18516). Peers dial by
        # hostname, so this goes over the tailnet; the Headscale ACL allows it too. The
        # exchange is not authenticated: pass gufo a --tp-control-token.
        networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ 18515 18516 ];

        networking.networkmanager.ensureProfiles.profiles.tbv0 = {
          connection = {
            id = "tbv0";
            type = "dummy";
            interface-name = "tbv0";
          };
          ipv4 = {
            method = "manual";
            address1 = cfg.address;
          };
          ipv6.method = "disabled";
        };
      };
    };
}
