# Headless server baseline: root access, hardened sshd, CLI tools, nix housekeeping.
{
  flake.modules.nixos.server = { pkgs, config, ... }: {
    documentation.nixos.enable = false;

    # A process stuck in the kernel (D state) cannot be killed, so a stop job waiting on
    # it hangs shutdown; with 90 s per unit and several units, a reboot once took 13 min
    # and ended in a manual power cycle. Bound it, and let the SP5100 TCO watchdog (on
    # every Strix Halo host) reset the board instead:
    # - DefaultTimeoutStopSec: give up on a unit after 30 s. Units that set their own
    #   timeout (postgresql: 120 s) keep it.
    # - reboot/poweroff.target: force the reboot/poweroff after 5 min in total.
    # - RebootWatchdogSec: hardware reset if the final shutdown stage hangs for 3 min.
    # - RuntimeWatchdogSec: hardware reset if PID 1 itself stops responding.
    systemd.settings.Manager = {
      DefaultTimeoutStopSec = "30s";
      RuntimeWatchdogSec = "30s";
      RebootWatchdogSec = "3min";
    };
    systemd.targets.reboot.unitConfig.JobTimeoutSec = "5min";
    systemd.targets.poweroff.unitConfig.JobTimeoutSec = "5min";
    # RebootWatchdogSec does not cover the kernel's own device_shutdown(): sp5100_tco asks
    # to be stopped on reboot (watchdog_stop_on_reboot()), and the reboot notifier runs
    # before device_shutdown() (kernel/reboot.c). A driver spinning there (seen with
    # thunderbolt_ibverbs: tb_ring_stop() on a freed NHI) hung until a power cycle. The
    # NMI watchdog detects it as a hard lockup: panic, and reboot 10 s after any panic.
    # At runtime a panic was already covered (PID 1 stops pinging the TCO).
    # On the command line, not sysctl: systemd-sysctl runs after systemd-modules-load,
    # too late for early units (usb4-h2h's SMU message).
    boot.kernelParams = [ "nmi_watchdog=panic" "panic=10" ];

    # Kill one process before the host runs out of memory: there is no swap, so it would stall
    # first. systemd-oomd doesn't fit: it acts on cgroup memory, which leaves out the GPU's (GTT),
    # most of what gufo uses. earlyoom watches MemAvailable, which GTT does lower.
    services.earlyoom = {
      enable = true;
      # earlyoom takes the lower of this percentage and -M below: -M always wins here.
      freeMemThreshold = 5;
      extraArgs = [
        # KiB available: SIGTERM below 768 MiB, SIGKILL below 384 MiB. Keep it under 1 GiB: gufo
        # fills memory down to about that when it streams experts, and that is normal.
        "-M" "786432,393216"
        # The largest process, not the highest oom_score: that one is often a small user process
        # (user sessions start at +200). RSS leaves out GTT too, so gufo gets a 3 GiB head start.
        "--sort-by-rss"
        "--prefer" "^[.]?gufo"
        "--avoid" "^(systemd.*|sshd.*|postgres|tailscaled|headscale|traefik|blocky|dockerd|containerd)$"
      ];
    };

    nix = {
      gc = {
        automatic = true;
        dates = "daily";
        options = "--delete-older-than 10d";
      };
      optimise.automatic = true;
      extraOptions = ''
        min-free = ${toString (100 * 1024 * 1024)}
        max-free = ${toString (1024 * 1024 * 1024)}
      '';
    };

    # Passwords (and hashedPasswordFile) apply on every switch, not only at user creation.
    users.mutableUsers = false;

    users.users.root = {
      # yescrypt hash (`mkpasswd -m yescrypt`), shared by every server host.
      hashedPasswordFile = config.sops.secrets.root-password.path;
      openssh.authorizedKeys.keys = [
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILj7IsDH+Zjvb8wx22OkYxFtS6u4CssIkFQ3S8xtCVkz federico@fedeizzo.dev"
      ];
    };

    sops.secrets.root-password = {
      sopsFile = ./user/root-password-servers-secrets.yaml;
      key = "root-password";
      neededForUsers = true;
    };

    services.openssh = {
      enable = true;
      allowSFTP = false; # Don't set this if you need sftp
      openFirewall = false;
      settings = {
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
        X11Forwarding = false;
        PermitRootLogin = "yes";
      };
    };

    environment.systemPackages = with pkgs; [
      # Ghostty's ssh-terminfo installs into ~/.terminfo, which the ephemeral root wipes.
      ghostty.terminfo
      htop
      fzf
      bat
      fd
      eza
      bottom
    ];

    programs = {
      bash = {
        shellAliases = {
          ls = "eza --icons --sort=type";
          ll = "eza -l --icons --sort=type";
          lll = "eza -l --icons --sort=type | less";
          lla = "eza -la --icons --sort=type";
          llt = "eza -T --icons --sort=type";
          cat = "bat";
          find = "fd";
        };
      };

      fzf.fuzzyCompletion = true;
      fzf.keybindings = true;
    };

    environment.shellAliases.highlight = "grep --color -z";
  };
}
