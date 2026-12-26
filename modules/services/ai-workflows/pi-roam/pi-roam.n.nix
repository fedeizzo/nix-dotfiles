# Pi Roam (https://pi.dev/roam): the Pi agent server, as a hardened systemd service. Its agents run
# arbitrary commands, so the unit sees only its own home: no other service's data, no user homes.
# They do hold the servers' shared SSH key, so they can log in as mixer, anvil and titan.
# Everything it writes (config, sessions, sign-ins, the agents' projects) is in /var/lib/pi-roam.
#
# Upgrade: run `update-pi-roam` in the devshell (it writes release.json), then deploy homelab.
#
# First sign-in: Roam refuses pi.fedeizzo.dev (403) until it is listed in its own settings.
#   ssh -L 8799:127.0.0.1:8799 root@homelab
#   su pi-roam -c pi-roam             # prints the owner link; open it on the laptop
#   then add pi.fedeizzo.dev under Settings, Public address
let
  # The official release: Roam itself, its own Node, and pi-env, the daemon that runs the agents.
  mkPiRoam = pkgs:
    let
      release = pkgs.lib.importJSON ./release.json;
      fetchPiece = piece: pkgs.fetchurl {
        url = "https://dl.earendil.com/pi-roam/stable/files/${piece.file}";
        inherit (piece) sha256;
      };
    in
    pkgs.stdenv.mkDerivation {
      pname = "pi-roam";
      version = release.piEnv;
      dontUnpack = true;
      dontStrip = true;
      nativeBuildInputs = [ pkgs.autoPatchelfHook ];
      buildInputs = [ pkgs.stdenv.cc.cc.lib ];
      # The layout its launcher expects: node and pi-env beside node_modules.
      installPhase = ''
        root=$out/lib/pi-roam
        mkdir -p $root/node $root/pi-env $out/bin
        tar xzf ${fetchPiece release.pieces.pi-roam} -C $root
        tar xzf ${fetchPiece release.pieces.node} -C $root/node
        tar xzf ${fetchPiece release.pieces.pi-env} -C $root/pi-env
        ln -s $root/bin/pi-roam $out/bin/pi-roam
      '';
      # Only node is linked dynamically. The .so files in node_modules are WebAssembly.
      dontAutoPatchelf = true;
      postFixup = "autoPatchelf $out/lib/pi-roam/node";
      doInstallCheck = true;
      installCheckPhase = "HOME=$TMPDIR $out/bin/pi-roam --version";
      meta = {
        mainProgram = "pi-roam";
        platforms = [ "x86_64-linux" ];
      };
    };
in
{
  perSystem = { pkgs, ... }: {
    devshells.default.commands = [
      {
        help = "🥧 Pin the latest Pi Roam release (deploy homelab afterwards).";
        name = "update-pi-roam";
        command = ''
          set -euo pipefail
          file="$PRJ_ROOT/modules/services/ai-workflows/pi-roam/release.json"
          new=$(${pkgs.curl}/bin/curl -fsS https://dl.earendil.com/pi-roam/stable/manifest.json | ${pkgs.jq}/bin/jq -e '
            if .format != 2 then error("unknown manifest format") else . end
            | {build, piEnv, pieces: {
                "pi-roam": .pieces["pi-roam"],
                node: .pieces.node["linux-x64"],
                "pi-env": .pieces.piEnv["linux-x64"]
              }}')
          echo "$(${pkgs.jq}/bin/jq -r .piEnv "$file") -> $(${pkgs.jq}/bin/jq -r .piEnv <<< "$new")"
          printf '%s\n' "$new" > "$file"
        '';
        category = "🔧 System administration";
      }
    ];
  };

  flake.modules.nixos.pi-roam = { pkgs, lib, inputs, config, ... }:
    let
      port = 8799;
      stateDir = "/var/lib/pi-roam";
      package = mkPiRoam pkgs;
      osConfig = config;
    in
    {
      # fixed ids: the state lives on /persist across the ephemeral root
      users.users.pi-roam = {
        isSystemUser = true;
        uid = 951;
        group = "pi-roam";
        home = stateDir;
        shell = pkgs.zsh;
        # Federico's key: log in as pi-roam to work in the agents' environment
        openssh.authorizedKeys.keys = [
          "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILj7IsDH+Zjvb8wx22OkYxFtS6u4CssIkFQ3S8xtCVkz federico@fedeizzo.dev"
        ];
      };
      users.groups.pi-roam.gid = 951;

      # The same environment as the server logins (mixer, anvil, titan), for the agents and over
      # ssh. useUserPackages (set with mixer) puts it in /etc/profiles/per-user/pi-roam.
      home-manager.users.pi-roam = { config, ... }: {
        imports = with inputs.self.modules.homeManager; [
          cli-core cli-net cli-vcs cli-nix
          zsh starship direnv
          git jujutsu languages claude pi
          ssh # host aliases
          profile-personal # commit identity: the agents commit as Federico
        ];
        home = {
          username = "pi-roam";
          homeDirectory = stateDir;
          stateVersion = "26.11";
          packages = [
            # hc, without the Collie web bridge that mixer, anvil and titan also run
            inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.herdr-core
            # To develop plugins: the pi-roam command, and Roam's own Node as `node`, since its
            # checks refuse the older one in nixpkgs.
            package
            (lib.hiPrio (pkgs.runCommand "pi-roam-node" { } ''
              mkdir -p $out/bin
              ln -s ${package}/lib/pi-roam/node/bin/node $out/bin/node
            ''))
          ];
          # The servers' shared key (ssh-key.n.nix). Linked here and not by sops, which would
          # create ~/.ssh owned by root.
          file.".ssh/id_ed25519".source =
            config.lib.file.mkOutOfStoreSymlink osConfig.sops.secrets.pi-roam-ssh-key.path;
        };
        # Roam reads its own models.json, not pi's: give it the same llama-swap models, with their
        # context sizes. Keep the provider's name: saved sessions and defaults refer to it.
        # Roam reads `models` as chat models only, and drops a whole custom provider if one of them
        # is a classifier. Its classifiers are the built-in providers' own, with just the address
        # changed: TypeSafe's `jev-latest` sent to llama-swap, where it is an alias of d1 (d1.nix).
        xdg.configFile."pi/server/default/models.json".text =
          let
            inherit (config.programs.pi-coding-agent.models.providers) llamaswap;
          in
          builtins.toJSON {
            providers.llama-fedeizzo = llamaswap // {
              models = lib.filter (model: (model.type or "chat") == "chat") llamaswap.models;
            };
            providers.typesafe = { inherit (llamaswap) baseUrl apiKey; };
          };
      };

      environment.systemPackages = [ package ]; # for the first sign-in

      systemd.services.pi-roam = {
        description = "Pi Roam agent server";
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        environment = {
          HOME = stateDir;
          SHELL = "${pkgs.bashInteractive}/bin/bash";
        };
        # What the agents can run: the home-manager profile and the basics to build things. They
        # can get the rest with `nix shell`.
        path = [ "/etc/profiles/per-user/pi-roam" ] ++ (with pkgs; [
          bashInteractive
          curl
          gcc
          git
          gnumake
          gnutar
          gzip
          nix
          nodejs
          openssh
          python3
          unzip
          which
        ]);
        serviceConfig = {
          User = "pi-roam";
          Group = "pi-roam";
          WorkingDirectory = stateDir;
          # Roam listens on loopback only, where Traefik reaches it.
          ExecStart = "${package}/bin/pi-roam server --port ${toString port}";
          Restart = "on-failure";
          RestartSec = 5;
          MemoryMax = "4G";

          # The file system is read-only and the data of everything else is hidden.
          ProtectSystem = "strict";
          ProtectHome = "tmpfs";
          TemporaryFileSystem = [ "/var:ro" "/persist:ro" ];
          BindPaths = [ stateDir ];
          PrivateTmp = true;
          PrivateDevices = true;

          NoNewPrivileges = true;
          CapabilityBoundingSet = "";
          ProtectClock = true;
          ProtectControlGroups = true;
          ProtectKernelLogs = true;
          ProtectKernelModules = true;
          ProtectKernelTunables = true;
          RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" "AF_NETLINK" ];
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          SystemCallArchitectures = "native";
          UMask = "0077";
        };
      };

      fi.services = [
        {
          name = "pi-roam";
          subdomain = "pi";
          host = "127.0.0.1";
          inherit port;
          isExposed = false;
          authType = "none"; # its own sign-in
          dashboardSection = "Tools";
          dashboardIcon = "pi-coding-agent";
          toPersist = [
            {
              directory = stateDir;
              user = "pi-roam";
              group = "pi-roam";
              mode = "u=rwx,g=,o=";
            }
          ];
          toBackup = [ "/persist${stateDir}" ];
        }
      ];
    };
}
