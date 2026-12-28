{
  flake.modules.nixos.books = { config, lib, pkgs, ... }:
  let
    socketProxyd = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd";
    shelfmarkPort = config.services.shelfmark.environment.FLASK_PORT;
    shelfmarkUpstreams = {
      prowlarr = config.services.prowlarr.settings.server.port;
      deluge-web = config.services.deluge.web.port;
    };

    # nixpkgs-unstable has 1.8.0. Drop this once nixpkgs has 1.9.1 or later.
    shelfmark = pkgs.shelfmark.overrideAttrs (finalAttrs: prev: {
      version = "1.9.1";
      src = prev.src.override {
        tag = "v${finalAttrs.version}";
        hash = "sha256-igIsOlDLcJ5jlfgDFIYYGjg2z7xMJ0erxW9T3P+W1/M=";
      };
      pythonPath = prev.pythonPath ++ [ pkgs.python314Packages.socksio ];
      installPhase = lib.replaceStrings [ "${prev.passthru.frontend}" ] [ "${finalAttrs.passthru.frontend}" ] prev.installPhase;
      passthru = prev.passthru // {
        frontend = prev.passthru.frontend.overrideAttrs (frontendPrev: {
          inherit (finalAttrs) version src;
          npmDepsHash = "sha256-fnb/mIhhlS5ZGMQC9etE6jiNEOSIIy5RPXiroLR+4dw=";
          npmDeps = frontendPrev.npmDeps.overrideAttrs {
            inherit (finalAttrs) src;
            outputHash = "sha256-fnb/mIhhlS5ZGMQC9etE6jiNEOSIIy5RPXiroLR+4dw=";
          };
        });
      };
    });

    calibreLibrary = config.services.calibre-web.options.calibreLibrary;
    audiobooks = "/var/lib/audiobookshelf/data/Audiobooks";
    booksInbox = "/var/lib/shelfmark/books";
    importQueue = "/var/lib/shelfmark/import";
    importFailed = "/var/lib/shelfmark/import-failed";

    # Shelfmark runs this after each finished download, with the file, or with the destination
    # directory when there are several. A rename makes the import see only complete files.
    queueImport = pkgs.writeShellScript "shelfmark-queue-import" ''
      shopt -s nullglob
      case "$1" in
        ${booksInbox}) files=(${booksInbox}/*) ;;
        ${booksInbox}/*) files=("$1") ;;
        *) exit 0 ;; # audiobooks stay where audiobookshelf reads them
      esac
      [ ''${#files[@]} -eq 0 ] || ${pkgs.coreutils}/bin/mv -f -- "''${files[@]}" ${importQueue}/
    '';
  in
  {

    # Calibre-web
    services.calibre-web = {
      enable = true;
      user = "calibre-server";
      group = "calibre-server";
      listen.port = 44533;
      listen.ip = "0.0.0.0";
      openFirewall = false;
      options = {
        calibreLibrary = "/var/lib/calibre-web";
        enableBookConversion = true;
        enableBookUploading = true;
        enableKepubify = true;
      };
    };

    users.users.calibre-server = {
      uid = 206;
      group = "calibre-server";
    };
    users.groups.calibre-server.gid = 206;

    services.fail2ban = {
      jails = {
        calibre-web-bruteforce.settings = {
          enabled = true;
          filter = "calibre-web-bruteforce";
          backend = "systemd";
          journalmatch = "_SYSTEMD_UNIT=calibre-web.service";
          port = toString config.services.calibre-web.listen.port;
          maxretry = 5;
          findtime = 600;
        };
      };
    };

    environment.etc."fail2ban/filter.d/calibre-web-bruteforce.conf".text = ''
      [Definition]
      failregex = ^.*WARN .* Login failed for user "[^"]*" IP-address: <HOST>.*$
      ignoreregex =
    '';


    services.audiobookshelf = {
      enable = true;
      port = 41823;
      user = "calibre-server";
      group = "calibre-server";
    };

    # Book search and requests. Everything else is set in its web UI: a variable here locks its field.
    services.shelfmark = {
      enable = true;
      package = shelfmark;
      environment = {
        INGEST_DIR = booksInbox;
        CUSTOM_SCRIPT = "${queueImport}";
        CUSTOM_SCRIPT_PATH_MODE = "absolute";
        SOCKETIO_ALLOWED_ORIGINS = "https://shelfmark.fedeizzo.dev"; # else live updates are refused
        # Open browser tabs hold a live connection. gunicorn waits 30s for them by default, which is
        # also when systemd kills the service.
        GUNICORN_CMD_ARGS = "--graceful-timeout 5";

        # Login with Authentik (application slug: shelfmark, redirect URI
        # https://shelfmark.fedeizzo.dev/api/auth/oidc/callback). The client ID and secret are in shelfmark.env.
        AUTH_METHOD = "oidc";
        DISABLE_LOCAL_AUTH = "true"; # else OIDC needs a local admin account first
        OIDC_AUTO_REDIRECT = "true";
        OIDC_DISCOVERY_URL = "https://auth.fedeizzo.dev/application/o/shelfmark/.well-known/openid-configuration";
        OIDC_USE_ADMIN_GROUP = "true";
        OIDC_ADMIN_GROUP = "authentik Admins";
      };
    };
    sops.secrets.shelfmark-oidc-client-id = {
      sopsFile = ./shelfmark-homelab-secrets.yaml;
      key = "oidc-client-id";
    };
    sops.secrets.shelfmark-oidc-client-secret = {
      sopsFile = ./shelfmark-homelab-secrets.yaml;
      key = "oidc-client-secret";
    };
    sops.templates."shelfmark.env" = {
      content = ''
        OIDC_CLIENT_ID=${config.sops.placeholder.shelfmark-oidc-client-id}
        OIDC_CLIENT_SECRET=${config.sops.placeholder.shelfmark-oidc-client-secret}
      '';
      restartUnits = [ "shelfmark.service" ];
    };
    # Native FlareSolverr inside Deluge's VPN namespace for Shelfmark, so cf_clearance cookies match
    # Shelfmark's VPN exit IP (docker-flaresolverr stays on the host for Prowlarr).
    services.flaresolverr.enable = true;

    # Shelfmark shares Deluge's VPN network namespace (streaming.n.nix): without the tunnel it has no
    # network. The namespace has its own loopback, so socket proxies carry Traefik's connections in,
    # and shelfmark's connections to Prowlarr and Deluge's web UI out.
    systemd.services = {
      flaresolverr = {
        bindsTo = [ "deluge-vpn.service" ];
        after = [ "deluge-vpn.service" ];
        environment.HOST = "127.0.0.1";
        serviceConfig = {
          inherit (config.systemd.services.deluged.serviceConfig) NetworkNamespacePath BindReadOnlyPaths;
          InaccessiblePaths = [ "/run/nscd" ]; # use VPN resolv.conf without hiding RuntimeDirectory
        };
      };
      # A fixed user instead of the module's DynamicUser: the state directory is persisted, and the
      # books it writes have to be readable by calibre-web and audiobookshelf.
      shelfmark = {
        bindsTo = [ "deluge-vpn.service" ];
        after = [ "deluge-vpn.service" ];
        requires = map (name: "shelfmark-to-${name}.socket") (lib.attrNames shelfmarkUpstreams);
        serviceConfig = {
          DynamicUser = lib.mkForce false;
          User = "calibre-server";
          Group = "calibre-server";
          StateDirectory = lib.mkForce [ "shelfmark" "shelfmark/books" "shelfmark/import" "shelfmark/import-failed" ];
          StateDirectoryMode = "0750";
          inherit (config.systemd.services.deluged.serviceConfig) NetworkNamespacePath TemporaryFileSystem;
          ProtectHome = lib.mkForce "tmpfs"; # hides /home, except for Deluge's finished downloads
          BindReadOnlyPaths = config.systemd.services.deluged.serviceConfig.BindReadOnlyPaths
            ++ [ "/home/media/Downloads" ];
          ReadWritePaths = [ audiobooks ];
          EnvironmentFile = [ config.sops.templates."shelfmark.env".path ];
        };
      };
      shelfmark-proxy = {
        bindsTo = [ "deluge-vpn.service" ];
        after = [ "deluge-vpn.service" ];
        serviceConfig = {
          ExecStart = "${socketProxyd} 127.0.0.1:${shelfmarkPort}";
          NetworkNamespacePath = "/run/netns/deluge";
          DynamicUser = true;
        };
      };
      # Adds the queued books to calibre-web's library. calibredb copies them and skips the ones the
      # library has. What it can't add goes to import-failed, or the path unit would retry forever.
      shelfmark-import = {
        environment = { HOME = "/tmp"; CALIBRE_CONFIG_DIRECTORY = "/tmp/calibre"; };
        script = ''
          shopt -s nullglob
          for book in ${importQueue}/*; do
            out=$(${pkgs.calibre}/bin/calibredb add --recurse --with-library ${calibreLibrary} -- "$book" 2>&1) || true
            echo "$out"
            if [[ "$out" == *"Added book ids"* || "$out" == *"already exist in the database"* ]]; then
              rm -rf -- "$book"
            else
              echo "not imported: $book"
              mv -f -- "$book" ${importFailed}/
            fi
          done
        '';
        serviceConfig = {
          Type = "oneshot";
          User = "calibre-server";
          Group = "calibre-server";
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateNetwork = true;
          NoNewPrivileges = true;
          ReadWritePaths = [ calibreLibrary "/var/lib/shelfmark" ];
        };
      };
    } // lib.mapAttrs' (name: port: lib.nameValuePair "shelfmark-to-${name}" {
      serviceConfig = {
        ExecStart = "${socketProxyd} 127.0.0.1:${toString port}";
        DynamicUser = true;
      };
    }) shelfmarkUpstreams;

    systemd.paths.shelfmark-import = {
      wantedBy = [ "multi-user.target" ];
      pathConfig.DirectoryNotEmpty = importQueue;
    };
    systemd.tmpfiles.rules = [ "d ${audiobooks} 0755 calibre-server calibre-server -" ];

    systemd.sockets = {
      shelfmark-proxy = {
        wantedBy = [ "sockets.target" ];
        listenStreams = [ "127.0.0.1:${shelfmarkPort}" ];
      };
    } // lib.mapAttrs' (name: port: lib.nameValuePair "shelfmark-to-${name}" {
      bindsTo = [ "deluge-vpn.service" ];
      after = [ "deluge-vpn.service" ];
      before = [ "shelfmark.service" "shutdown.target" ];
      conflicts = [ "shutdown.target" ];
      # By default a socket starts before basic.target, so before the VPN can be up.
      unitConfig.DefaultDependencies = false;
      listenStreams = [ "127.0.0.1:${toString port}" ];
      socketConfig.NetworkNamespacePath = "/run/netns/deluge"; # listens there, the proxy runs outside
    }) shelfmarkUpstreams;

    # OCI Containers
    virtualisation.oci-containers.containers = {

      "bookbridge" = {
        image = "ghcr.io/cporcellijr/bookbridge:latest";
        autoStart = true;
        volumes = [
          "/var/lib/bookbridge:/data"
          "${config.services.calibre-web.options.calibreLibrary}:/books:ro"
        ];
        environment = {
          LLM_PROVIDER = "openai_compatible";
          LLM_BASE_URL = "https://llama.fedeizzo.dev/v1";
          OLLAMA_ENABLED = "true";
          TRANSCRIPTION_PROVIDER = "whispercpp";
          WHISPER_CPP_URL = "https://llama-swap.fedeizzo.dev";
          KOSYNC_ENABLED = "true";
          KOSYNC_PORT = "52914";
          CWA_ENABLED = "true";
          CWA_SERVER = "https://calibre.fedeizzo.dev";
          CALIBRE_LIBRARY_PATH = "/books";
          ABS_SERVER = "https://audiobookshelf.fedeizzo.dev";
        };
        extraOptions = [ "--network=host" ];
      };

      "epub2audiobook" = {
        image = "ghcr.io/p0n1/epub_to_audiobook:latest";
        autoStart = true;
        environment = {
          OPENAI_BASE_URL = "https://llama.fedeizzo.dev/v1";
          OPENAI_API_KEY = "sk-dummy";
        };
        volumes = [
          "/var/lib/epub2audiobook:/app"
        ];
        ports = [ "7860:7860" ];
        cmd = [ "python3" "/app_src/main_ui.py" "--host" "0.0.0.0" "--port" "7860" ];
      };
    };

    networking.firewall.interfaces.eth0.allowedTCPPorts = [ 52914 44533 ];

    environment.systemPackages = [ (pkgs.callPackage ./epub_to_audiobook.package { }) ];
    # nixos-26.11 marks gradio broken (its MCP integration needs mcp<2, fixed only on gradio's
    # 7.0-dev branch, gradio-app/gradio#13921). epub_to_audiobook never enables gradio's MCP
    # server and gradio imports mcp lazily, so allow it. Covers the internal
    # gradio-sans-reverse-dependencies copy too. Drop once gradio 7 lands in nixpkgs.
    nixpkgs.config.problems.handlers = {
      gradio.broken = "ignore";
      gradio-sans-reverse-dependencies.broken = "ignore";
    };

    # Dashboard & Persistence
    fi.services = [
      {
        name = "calibre";
        port = config.services.calibre-web.listen.port;
        dashboardSection = "Media";
        toPersist = [
          {
            directory = config.services.calibre-web.options.calibreLibrary;
            user = "calibre-server";
            group = "calibre-server";
            mode = "u=rwx,g=rx,o=rx";
          }
        ];
        toBackup = [
          "/persist${config.services.calibre-web.options.calibreLibrary}"
        ];
      }
      {
        name = "audiobookshelf";
        port = config.services.audiobookshelf.port;
        dashboardSection = "Media";
        isExposed = true;
        toPersist = [
          {
            directory = "/var/lib/audiobookshelf";
            user = "calibre-server";
            group = "calibre-server";
            mode = "u=rwx,g=rx,o=";
          }
        ];
        toBackup = [
          "/persist/var/lib/audiobookshelf"
        ];
      }
      {
        name = "shelfmark";
        port = lib.toInt config.services.shelfmark.environment.FLASK_PORT;
        isExposed = true;
        dashboardSection = "Exposed media";
        # No authType: shelfmark logs in with Authentik itself.
        toPersist = [
          {
            directory = "/var/lib/shelfmark";
            user = "calibre-server";
            group = "calibre-server";
            mode = "u=rwx,g=rx,o=";
          }
        ];
        toBackup = [
          "/persist/var/lib/shelfmark"
        ];
      }
      {
        name = "bookbridge";
        port = 5757;
        dashboardSection = "Media";
        toPersist = [
          {
            directory = "/var/lib/bookbridge";
            user = "root";
            group = "root";
            mode = "u=rwx,g=rx,o=";
          }
        ];
        toBackup = [
          "/persist/var/lib/bookbridge"
        ];
      }
      {
        name = "epub2audiobook";
        port = 7860;
        dashboardSection = "Media";
        toPersist = [
          {
            directory = "/var/lib/epub2audiobook";
            user = "root";
            group = "root";
            mode = "u=rwx,g=rx,o=";
          }
        ];
        toBackup = [
          "/persist/var/lib/epub2audiobook"
        ];
      }
    ];
  };
}
