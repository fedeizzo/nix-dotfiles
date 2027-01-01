{
  flake.modules.nixos.x1-nano = { username, pkgs, inputs, config, pkgs-unstable, ... }: {
    nixpkgs.overlays = [
      inputs.niri.overlays.niri
    ];
    home-manager = {
      useGlobalPkgs = true;
      useUserPackages = true;
      extraSpecialArgs = {
        inherit (config) sops;
        inherit username;
        inherit inputs;
        inherit pkgs-unstable;
      };
      backupFileExtension = "to_delete";
      sharedModules = [
        inputs.niri.homeModules.niri
        inputs.dms.homeModules.dank-material-shell
        inputs.dms.homeModules.niri
        inputs.dms-plugin-registry.homeModules.default
      ];

      users.${username} = {
        imports = with inputs.self.modules.homeManager; [
          bottom
          bitwarden
          # All cli domains: full desktop machine.
          cli-core
          cli-net
          cli-vcs
          cli-secrets
          cli-docs
          cli-media
          cli-desktop
          cli-nix
          direnv
          jujutsu
          desktop-environment
          zen
          zsh
          git
          starship
          languages
          nix-index
          pi
          misc
          nextcloud
          ntfy-desktop
          ssh
          nix-registry
          solaar
          stylix
          writer
          zathura
          zed
          profile-personal

          ghostty
          ai-tools
          antigravity
          codex
          claude
          herdr-app
        ];
        programs.home-manager.enable = true;

        # Second Claude account lives in its own CLAUDE_CONFIG_DIR (persisted).
        fi.herdr-app.usageLimits.accounts = [
          { id = "claude"; name = "Claude"; provider = "claude"; }
          { id = "claude-secondary"; name = "Claude 2"; provider = "claude"; home = "/home/${username}/.claude-secondary"; }
          { id = "codex"; name = "Codex"; provider = "codex"; }
          { id = "antigravity"; name = "Antigravity"; provider = "antigravity"; }
        ];

        programs.jujutsu.settings = {
          signing = {
            behavior = "force";
            backend = "ssh";
            key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIO6Avj6zHS7eo4ZgP0PowdbBOVwDysnCO+sjcCsr/t8p";
            backends.ssh = {
              program = toString (pkgs.writeShellScript "bitwarden-ssh-keygen" ''
                export SSH_AUTH_SOCK="/home/${username}/.bitwarden-ssh-agent.sock"
                exec ${pkgs.openssh}/bin/ssh-keygen "$@"
              '');
              allowed-signers = toString (pkgs.writeText "jj-allowed-signers" ''
                federico@fedeizzo.dev namespaces="git" ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIO6Avj6zHS7eo4ZgP0PowdbBOVwDysnCO+sjcCsr/t8p
              '');
            };
          };
          git.sign-on-push = true;
        };

        home = {
          stateVersion = "26.11";
          homeDirectory = "/home/${username}";
          username = "${username}";
        };

        xdg.configFile."nixpkgs/config.nix".text = ''
          {
            allowUnfree = true;
            joypixels.acceptLicense = true;
            permittedInsecurePackages = [ ];
          }
        '';
      };
    };

    users.users = {
      ${username} = {
        name = username;
        isNormalUser = true;
        createHome = true;
        extraGroups = [
          "wheel"
          "input"
          "uinput"
          "video"
          "bumblebee"
          "docker"
          "users"
          "networkmanager"
          "libvirtd"
          "audio"
          "dialout" # used to allow flash over serial port without root user
          "adbusers" # for adb android
          "keys" # required to have read access to /run/secrets.d (sops-nix)
          "greeter"
        ];
        shell = pkgs.zsh;
        hashedPasswordFile = config.sops.secrets."${username}-path".path;
      };
      root = {
        hashedPassword = "!";
      };
    };

    sops.secrets."${username}-path" = {
      neededForUsers = true;
    };
  };
}
