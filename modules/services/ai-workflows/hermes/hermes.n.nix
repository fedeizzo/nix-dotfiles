let
  # Hermes release: the input's tag and the version stamped into the build, bump both here.
  # The flake never passes a version, so Nix builds stamp 0.0.0 into install-stamp.json and
  # plugin installs fail their "needs Hermes >= x" check. The source can't supply it either:
  # pyproject.toml, uv.lock and package.json all say 0.0.0; the release lives only in git tags.
  hermesVersion = "1.1.2";
in
{
  # no nixpkgs follows: hermes pins its own nixpkgs (python family, uv2nix env)
  flake-file.inputs.hermes-agent.url = "github:NousResearch/hermes-agent/v${hermesVersion}";

  # Hermes agent, see https://hermesagent.com/docs/getting-started/nix-setup
  # Native mode (hardened systemd unit); messaging platform: Hermes Gadget devices at
  # wss://gadget.fedeizzo.dev/gadget (public, pairing + access token). Web UI: the gateway
  # Webapp on pan.fedeizzo.dev (tailnet only), signed in through authentik OIDC.
  flake.modules.nixos.hermes = { config, lib, pkgs, inputs, ... }:
    let
      cfg = config.services.hermes-agent;
      domain = "pan.fedeizzo.dev";
      webappPort = 9120;
      # Hermes Gadget plugin (ESP32 devices): WebSocket on loopback, public through traefik
      gadgetDomain = "gadget.fedeizzo.dev";
      gadgetPort = 8765;
      gadgetPath = "/gadget";
      # homelab llama-swap through traefik (internal, no auth); proxies forge, kronos, openrouter
      llamaSwap = "https://llama.fedeizzo.dev/v1";

      # hindsight memory plugin requirements: not in nixpkgs, not a hermes extra. Wheels with no
      # declared deps: everything they import (aiohttp, aiohttp-retry, pydantic, rich, ...) is
      # already in the sealed venv, and hermes refuses an extra whose closure collides with it.
      # aiohttp-retry (hindsight-client) is there only through the `daytona` group of the
      # default `full` package: a smaller package variant breaks the plugin at import.
      hermesPython = cfg.package.python.pkgs;
      mkWheel = pname: version: hash: hermesPython.buildPythonPackage {
        inherit pname version;
        format = "wheel";
        src = hermesPython.fetchPypi {
          inherit version hash;
          pname = builtins.replaceStrings [ "-" ] [ "_" ] pname;
          format = "wheel";
          dist = "py3";
          python = "py3";
        };
        dontCheckRuntimeDeps = true;
        doCheck = false;
      };
      hindsightPlugin = [
        (mkWheel "hindsight-client" "1.3.2" "sha256-PdnHIV+YByZ5oWEkfD55jDdw/aElAJl2c7QjZZ01keM=")
        (mkWheel "hindsight-embed" "1.3.2" "sha256-qXMHDennOaub5tJCYyZZY28OPsBDulRAS3oYZ1vNCxo=")
      ];
    in
    {
      imports = [ inputs.hermes-agent.nixosModules.default ];

      services.hermes-agent = {
        enable = true;
        # stamp the release the input is pinned to (see hermesVersion)
        package = inputs.hermes-agent.packages.${pkgs.stdenv.hostPlatform.system}.default.override {
          version = hermesVersion;
        };
        # hermes CLI on PATH, HERMES_HOME exported so the shell shares state with the gateway
        addToSystemPackages = true;

        # directly on /persist, not an impermanence bind mount: the module's activation
        # script writes config.yaml, .env and the workspace into stateDir, and at boot
        # (and on first deploy) it runs before the bind mount, which would hide them.
        stateDir = "/persist/var/lib/hermes";

        # no `hermes dashboard` backend unit: deprecated, the gateway Webapp replaces it
        backend.mode = "none";

        # Write lock off (see HERMES_MANAGED below): the Webapp and the CLI save to
        # config.yaml. On each activation the module deep-merges these settings over
        # it: keys set here go back to their Nix value, every other key (auxiliary
        # models, display, ...) is left to the UI. A key removed from here stays on disk.
        settings = {
          # OpenAI-compatible, no key needed
          model = {
            provider = "custom";
            base_url = llamaSwap;
            default = "ds4.1-pair"; # DeepSeek V4.1 split over homelab and forge
            # llama-swap does not report the window; matches ds41-pair.nix
            context_length = 524288;
          };
          # stale-stream deadline: without it Hermes waits 300s at most for the first token
          # on prompts over 100k tokens, too short to load the pair (about 3 minutes) and prefill
          # a long prompt cold. nemochonk may take up to its 1800s responseHeader timeout.
          providers.custom = {
            stale_timeout_seconds = 1800;
            request_timeout_seconds = 1800;
          };
          # voice: lfm3-audio on the GPU through llama-swap's OpenAI audio endpoints. On kronos:
          # a local model on homelab would unload ds4.1-pair, which takes all of its memory.
          # The `openai` STT provider takes its URL and key from the environment below.
          stt = {
            provider = "openai";
            openai = {
              model = "kronos/lfm3-audio-asr-gpu"; # /v1/audio/transcriptions
              timeout = 120; # cold start: llama-swap loads the model on first request
            };
          };
          tts = {
            provider = "openai";
            openai = {
              base_url = llamaSwap;
              model = "kronos/lfm3-audio-tts-gpu"; # /v1/audio/speech
              voice = "female"; # built-in voices: female, male
            };
          };
          toolsets = [ "all" ];
          # Nextcloud calendar and tasks (mcp module). The other servers were added in the UI.
          mcp_servers.nextcloud.url = "https://mcp.fedeizzo.dev/nextcloud/mcp";
          memory = {
            # long-term memory: the homelab hindsight server (see HINDSIGHT_* below). The
            # built-in stores stay on; the plugin mirrors their writes into the bank.
            provider = "hindsight";
            memory_enabled = true;
            user_profile_enabled = true;
          };

          # Webapp served by the gateway on loopback, traefik in front (a loopback proxy
          # is trusted for X-Forwarded-* without dashboard.trusted_proxies). The
          # non-loopback public_url turns the sign-in gate on; without a provider the
          # listener fails closed.
          webapp = {
            enabled = true;
            host = "127.0.0.1";
            port = webappPort;
            public_url = "https://${domain}";
          };

          # Hermes Gadget platform (the `gadget` plugin, installed with `hermes plugins install`).
          # Loopback only: devices reach it as wss://gadget.fedeizzo.dev/gadget, traefik
          # terminating TLS (Let's Encrypt, which the firmware trusts). Public endpoint: access
          # is guarded by device pairing (`hermes gadget pair`), the per-device key (HMAC
          # challenge) and GADGET_ACCESS_TOKEN from the sops env. Never set GADGET_ALLOW_ALL_USERS.
          # The listener binds at gateway start: host/port/path changes need a restart.
          platforms.gadget = {
            enabled = true;
            extra = {
              host = "127.0.0.1";
              port = gadgetPort;
              path = gadgetPath;
            };
          };

          # authentik OAuth2 provider (slug: pan): confidential client, PKCE S256 on top,
          # redirect URI https://pan.fedeizzo.dev/auth/callback. Everyone authentik lets
          # into the application acts as the owner: bind it to a single user.
          # Client id and secret come from sops (HERMES_DASHBOARD_OIDC_CLIENT_ID/_SECRET).
          dashboard.oauth = {
            provider = "self-hosted";
            self_hosted = {
              issuer = "https://auth.fedeizzo.dev/application/o/pan/";
              # offline_access: authentik only issues a refresh token for it. The session is the
              # ID token, which expires with the provider's access token validity (5 min by
              # default); without a refresh token every expiry means signing in again.
              scopes = "openid profile email offline_access";
            };
          };
        };

        # copied into $HERMES_HOME/.env at activation (after sops), read by the gateway.
        # Add platform tokens (e.g. TELEGRAM_BOT_TOKEN) to the same file.
        environmentFiles = [
          config.sops.secrets.hermes-env.path
          # HINDSIGHT_API_KEY for the hindsight plugin (hindsight module's sops template)
          config.sops.templates."hermes-hindsight.env".path
        ];

        # the hindsight plugin's venv requirements (its install refuses without them)
        extraPythonPackages = hindsightPlugin;

        # bubblewrap terminal backend plugin (terminal.backend: bubblewrap): every terminal and
        # execute_code command runs in its own bwrap sandbox, under prlimit limits
        extraPackages = [
          pkgs.bubblewrap
          pkgs.util-linux # prlimit
        ];

        # not secret: llama-swap needs no key, but the openai STT/TTS providers want one set
        environment = {
          STT_OPENAI_BASE_URL = llamaSwap;
          VOICE_TOOLS_OPENAI_KEY = "none";
          # hindsight plugin: the loopback server from the hindsight module, no API key.
          # HINDSIGHT_MODE only applies while $HERMES_HOME/hindsight/config.json is absent.
          HINDSIGHT_MODE = "local_external";
          HINDSIGHT_API_URL = "http://127.0.0.1:8888";
        };
      };

      # dotenv: HERMES_DASHBOARD_OIDC_CLIENT_ID, HERMES_DASHBOARD_OIDC_CLIENT_SECRET,
      # GADGET_ACCESS_TOKEN (shared token every gadget presents, also set on the device)
      sops.secrets.hermes-env = {
        format = "dotenv";
        mode = "0400"; # read by the activation script (root), not the service
        restartUnits = [ "hermes-agent.service" ];
        sopsFile = ./hermes-homelab-secrets.env;
        key = ""; # to map the whole file as a secret
      };

      # fixed ids: state lives on /persist across the ephemeral root. Not 971: homelab's
      # dynamic allocator already gave it to gufo / pan-dev-client
      users.users.${cfg.user} = {
        uid = 950;
        extraGroups = [ "gufo" "video" "render" ];
        # Federico's key: log in as hermes to inspect or debug its environment
        openssh.authorizedKeys.keys = [
          "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILj7IsDH+Zjvb8wx22OkYxFtS6u4CssIkFQ3S8xtCVkz federico@fedeizzo.dev"
        ];
      };
      users.groups.${cfg.group}.gid = 950;

      # the hermes user's CLI tools, from the same home-manager sets as anvil and titan. Not
      # cli-secrets (password vault), docs, media or desktop. useUserPackages (set with
      # mixer) puts them in /etc/profiles/per-user/hermes, which the bwrap sandbox sees
      # through its read-only bind of /.
      home-manager.users.${cfg.user} = {
        imports = with inputs.self.modules.homeManager; [
          cli-core cli-net cli-vcs cli-nix
          git jujutsu languages claude pi
          ssh # host aliases (mixer, anvil, titan; root ones fail: the key is not authorized for root)
          # commit identity (federico@fedeizzo.dev): the agent commits as Federico
          profile-personal
        ];
        home = {
          username = cfg.user;
          homeDirectory = config.users.users.${cfg.user}.home;
          stateVersion = "26.11";
          packages = [ pkgs.tmux ]; # interactive pi sessions, driven by the pi-coding-agent skill
        };
      };

      # GitHub access without the key in reach of the agent. It is the shared servers key
      # (ssh-key.n.nix), root-only at /run/secrets/hermes-ssh-key. hermes-ssh-agent runs
      # ssh-agent as hermes (stock ssh-agent rejects other uids, root excepted); root loads
      # the key into it (the + command), so
      # hermes never reads the file. ssh-agent is non-dumpable (no same-uid ptrace or
      # /proc/<pid>/mem) and the bwrap sandbox has its own pid namespace: commands can only
      # ask the agent to sign, and -h github.com limits signing to GitHub's host key. The
      # socket is outside /run/user, which the sandbox hides, so git there reaches it.

      programs.ssh.knownHosts."github.com".publicKey =
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl";

      systemd.services.hermes-ssh-agent = {
        description = "ssh-agent holding the servers key for Hermes (GitHub signing only)";
        wantedBy = [ "hermes-agent.service" ];
        before = [ "hermes-agent.service" ];
        environment.SSH_AUTH_SOCK = "/run/hermes-ssh-agent/agent.sock";
        serviceConfig = {
          User = cfg.user;
          Group = cfg.group;
          RuntimeDirectory = "hermes-ssh-agent";
          RuntimeDirectoryMode = "0700";
          ExecStart = "${pkgs.openssh}/bin/ssh-agent -D -a /run/hermes-ssh-agent/agent.sock";
          ExecStartPost = "+${pkgs.writeShellScript "hermes-ssh-agent-load" ''
            for _ in $(seq 50); do [ -S "$SSH_AUTH_SOCK" ] && break; sleep 0.1; done
            ${pkgs.openssh}/bin/ssh-add -q -h github.com ${config.sops.secrets.hermes-ssh-key.path}
          ''}";
          Restart = "on-failure";
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          RestrictAddressFamilies = [ "AF_UNIX" ];
          PrivateNetwork = true;
        };
      };

      systemd.services.hermes-agent = {
        # the module sets PATH to store paths only: add the home-manager profile
        path = [ "/etc/profiles/per-user/${cfg.user}" ];
        wants = [ "llama-swap.service" "hindsight.service" "hermes-ssh-agent.service" ];
        after = [ "llama-swap.service" "hindsight.service" ];
        # the module sets HERMES_MANAGED=nixos, which blocks every config write (the
        # Webapp could not save). "false" is Hermes' explicit opt-out; the env var wins
        # over the .managed marker, which is only read when the variable is empty.
        environment.HERMES_MANAGED = lib.mkForce "false";
        # git signs through hermes-ssh-agent; the key itself is never readable by hermes.
        # -F none: in the sandbox's user namespace root-owned files show as nobody, so ssh
        # refuses /etc/ssh/ssh_config's systemd include ("Bad owner or permissions")
        environment.GIT_SSH_COMMAND = "ssh -F none -o IdentityAgent=/run/hermes-ssh-agent/agent.sock -o UserKnownHostsFile=/etc/ssh/ssh_known_hosts -o StrictHostKeyChecking=yes";
        # the module only rewrites config.yaml/.env at activation; the gateway reads
        # webapp, stt/tts and other settings at start, so restart it when they change
        # (sops restartUnits covers the secrets file)
        restartTriggers = [
          (builtins.toJSON cfg.settings)
          (builtins.toJSON cfg.environment)
        ];

        # on top of the module's NoNewPrivileges, ProtectSystem=strict, PrivateTmp.
        # No MemoryDenyWriteExecute (python/node JITs in agent tools) and no
        # SystemCallFilter: the agent runs arbitrary shell tools.
        serviceConfig = {
          # not ProtectHome: it also hides /run/user, and cron needs /run/user/<uid>/bus
          # (systemd-run --user --scope). Hide the home dirs alone.
          InaccessiblePaths = [ "-/home" "-/root" ];
          # the gateway drains running turns and cron jobs on stop (cron_drain_timeout 30s)
          # and asks for >= 70s, else systemd may SIGKILL it mid-drain
          TimeoutStopSec = lib.mkForce 90;
          # GPU: PrivateDevices would hide /dev/dri and /dev/kfd; allow only those
          PrivateDevices = false;
          DevicePolicy = "closed"; # keeps /dev/null, zero, random, tty, etc.
          DeviceAllow = [ "char-drm rw" "/dev/kfd rw" ];
          SupplementaryGroups = [ "video" "render" ];
          # no ProtectProc: Hermes fingerprints kanban workers with PID 1's start time. With
          # /proc/1 hidden the gateway records it empty, and a dispatcher outside the unit
          # (`hermes kanban dispatch` over ssh) takes its live workers for crashed.
          ProtectClock = true;
          # no ProtectHostname, ProtectKernelLogs, ProtectKernelTunables: each overmounts part
          # of /proc, and the kernel refuses a new proc mount (bwrap --proc, the bubblewrap
          # plugin) while the visible one is covered: "Can't mount proc on /proc: Operation
          # not permitted". The bwrap sandbox makes them private for the commands it runs.
          ProtectKernelModules = true;
          ProtectControlGroups = true;
          CapabilityBoundingSet = "";
          RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" "AF_NETLINK" ];
          # no RestrictNamespaces: bwrap needs unprivileged user, pid, mount, net, ipc, uts
          # and cgroup namespaces
          RestrictRealtime = true;
          # no RestrictSUIDSGID: the module makes HERMES_HOME dirs setgid (2770) and plugin
          # staging copies them with their mode, which it turns into EPERM. NoNewPrivileges
          # already keeps setuid/setgid bits from granting anything on exec.
          LockPersonality = true;
          SystemCallArchitectures = "native";
        };
      };

      # interactive shells don't see the service env and would read the .managed marker
      environment.variables.HERMES_MANAGED = "false";

      fi.services = [
        {
          name = "hermes";
          subdomain = "pan";
          port = webappPort;
          # not exposed: tailnet only. No traefik forward-auth: Hermes signs in with
          # authentik itself (OIDC), as open-webui does.
          isExposed = false;
          dashboardSection = "Tools";
          # stateDir already lives on /persist: nothing to bind-mount
          toBackup = [
            cfg.stateDir
          ];
        }
        {
          # gadget WebSocket, exposed: devices connect from outside the home network (phone
          # hotspot) without being on the tailnet. No forward-auth: the firmware can't sign in.
          name = "hermes-gadget";
          subdomain = "gadget";
          port = gadgetPort;
          isExposed = true;
          # a WebSocket endpoint, not a page: / answers 404
          shouldMonitorUptime = false;
          shouldBeInDashboard = false;
          dashboardSection = "Tools";
        }
      ];

      # Public, pre-auth surface: the plugin has no connection cap and holds each socket up to
      # 10s per handshake step, so cap it at the edge, per client IP. A WebSocket counts as
      # in flight for as long as it is open: 8 is room for several gadgets behind one NAT.
      services.traefik.dynamicConfigOptions.http = {
        middlewares = {
          hermes-gadget-ratelimit.rateLimit = {
            average = 30; # new connections per minute
            period = "1m";
            burst = 10;
          };
          hermes-gadget-inflight.inFlightReq.amount = 8;
        };
        # only the gadget path reaches the plugin; anything else on the host gets traefik's 404
        routers.hermes-gadget = {
          rule = lib.mkForce "Host(`${gadgetDomain}`) && Path(`${gadgetPath}`)";
          # appended to the router generated from fi.services below
          middlewares = [ "hermes-gadget-ratelimit" "hermes-gadget-inflight" ];
        };
      };
    };
}
