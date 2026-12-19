{
  flake.modules.nixos.x1-nano = { username, ... }: {
    environment.persistence."/persist" = {
      directories = [
        "/var/lib/bluetooth"
        "/var/lib/libvirt"
        "/var/lib/fprint"
        "/var/lib/tailscale"
        "/var/lib/dms-greeter"
      ];
      files = [
        "/root/.gitconfig"
      ];
      users.${username} = {
        directories = [
          # Personal files
          ".gnupg"
          ".ssh"
          "docs"
          "nix-dotfiles"
          "notes"
          "zettelkasten"
          "Documents"

          # AppData
          ".local"
          {
            directory = ".codex"; # Login credentials (auth.json), sessions, and runtime state.
            mode = "0700";
          }
          {
            directory = ".claude"; # Login credentials, sessions, and runtime state.
            mode = "0700";
          }
          {
            directory = ".claude-secondary"; # Second Claude account (CLAUDE_CONFIG_DIR).
            mode = "0700";
          }
          ".pi"
          ".steam" # Steam registry.vdf and symlinks; game data is in .local/share/Steam
          ".pki" # NSS cert db (Steam web helper, Chromium)
          ".gemini"

          # Config
          ".config/Bitwarden"
          ".config/Bitwarden CLI"
          ".config/borg"
          ".config/chromium"
          ".config/cni"
          ".config/emacs"
          ".config/gh"
          ".config/herdr"
          ".config/herdr-app"
          ".config/pulse"
          ".config/rbw"
          ".config/rclone"
          ".config/Moonlight Game Streaming Project"
          ".config/FreeCAD"
          ".config/BambuStudio"
          ".config/OrcaSlicer"
          ".config/zed"
          ".zen"
          ".config/Nextcloud"
          ".config/libreoffice"
          ".config/niri"
          ".config/tailscale"
          ".config/zsh"

          # Cache
          ".cargo"
          ".mozilla"
          ".cache/chromium"
          ".cache/emacs"
          ".cache/mozilla/firefox"
          ".cache/nix"
          ".cache/nix-index"
          ".cache/rbw"
          ".cache/Moonlight Game Streaming Project"
          ".cache/FreeCAD"
          ".cache/bambu-studio"
          ".cache/orca-slicer"
          ".cache/zed"
          ".cache/zen"
          ".cache/mesa_shader_cache" # GPU shader cache; avoids stutter after reboot
          ".cache/Nextcloud"
          # DMS 2 uses ~/.cache/dms, but its migration makes that a symlink to this dir, and
          # systemd can't bind-mount over a symlink: persist the real dir.
          ".cache/DankMaterialShell"
        ];
        files = [
          # Personal files
          ".aspell.en.prepl"
          ".aspell.en.pws"
          ".claude.json" # Claude Code account/onboarding state for ~/.claude.

          # Config
          ".config/user-dirs.locale"
          ".config/hypr/config.conf"

          # Cache
          ".cache/rofi-2.sshcache"
          ".cache/rofi-3.runcache"
          ".cache/rofi3.druncache"
          ".cache/rofi3.filebrowsercache"

          ".config/kwinoutputconfig.json"
          ".config/codebook/codebook.toml" # spellcheck in zed
        ];
      };
    };
  };
}
