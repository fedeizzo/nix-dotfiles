# The `anvil` login on forge, with its home-manager environment.
{
  flake.modules.nixos.forge = { pkgs, inputs, pkgs-unstable, username, ... }: {
    imports = [
      inputs.home-manager.nixosModules.home-manager
    ];

    home-manager = {
      useGlobalPkgs = true;
      useUserPackages = true;
      extraSpecialArgs = {
        inherit inputs;
        inherit pkgs-unstable;
        inherit username;
      };
      backupFileExtension = "to_delete";

      users.${username} = {
        imports = with inputs.self.modules.homeManager; [
          antigravity
          codex
          claude
          # Server host: no docs/media/desktop cli domains.
          # cli-secrets kept pending Federico's decision (usage unknown on forge).
          cli-core
          cli-net
          cli-vcs
          cli-secrets
          cli-nix
          direnv
          jujutsu
          zsh
          git
          starship
          languages
          nix-index
          profile-personal
          pi
          collie
          ssh-agent
          ssh
        ];
        home = {
          stateVersion = "26.11";
          homeDirectory = "/home/${username}";
          username = username;
        };
        programs.home-manager.enable = true;

        # Proxied by homelab's traefik over the tailnet (see the forge firewall).
        fi.collie = {
          enable = true;
          publicHost = "collief.fedeizzo.dev";
          bindHost = "0.0.0.0"; # LAN firewall only opens 22; tailscale0 opens 8787
        };

        xdg.configFile."nixpkgs/config.nix".text = ''
          {
            allowUnfree = true;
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
        description = "Anvil";
        # no wheel or docker: the hermes agent holds the shared servers key (ssh-key.n.nix), so
        # these logins must not be root-equivalent. Admin goes through root (its own key).
        extraGroups = [ "networkmanager" "render" "video" "gufo" ];
        shell = pkgs.zsh;
        hashedPassword = "$y$j9T$tH3Iu/T7QJDOwQY4H/.vR1$Ub3s.9LSZrJ8BBZU1Rn00pbZufmwO2mit4LBVCCbf7A";
        openssh.authorizedKeys.keys = [
          "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILj7IsDH+Zjvb8wx22OkYxFtS6u4CssIkFQ3S8xtCVkz federico@fedeizzo.dev"
        ];
      };
    };

    # Root is wiped on boot (see ephemeral-root); keep the home directory.
    environment.persistence."/persist".directories = [
      {
        directory = "/home/${username}";
        user = username;
        group = "users";
        mode = "u=rwx,g=,o=";
      }
    ];
  };
}
