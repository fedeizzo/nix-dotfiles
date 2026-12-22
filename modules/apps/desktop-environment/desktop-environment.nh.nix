{
  flake-file.inputs.niri.url = "github:sodiboo/niri-flake";
  flake-file.inputs.dms.url = "github:AvengeMedia/DankMaterialShell/stable";
  flake-file.inputs.dms-plugin-registry.url = "github:AvengeMedia/dms-plugin-registry";
  # The greeter moved out of the DMS flake in DMS 2; track the matching stable branch.
  flake-file.inputs.dank-greeter.url = "github:duxlabs-dev/dux-greeter/stable-2.1";

  flake.modules.nixos.desktop-environment = { inputs, pkgs, lib, ... }: {
    imports = [
      inputs.dank-greeter.nixosModules.default
    ];
    programs.dms-greeter = {
      enable = true;
      compositor.name = "niri";
      compositor.customConfig = ''
        hotkey-overlay {
          skip-at-startup
        }
        environment {
          DMS_RUN_GREETER "1"
        }
        gestures {
          hot-corners {
            off
          }
        }
        layout {
          background-color "#000000"
        }
      '';
      logs = {
        save = true;
        path = "/tmp/dms-greeter.log";
      };
    };
    programs.dconf.enable = true;
    environment.systemPackages = with pkgs; [
      xwayland-satellite # xwayland support
    ];
    environment.pathsToLink = [ "/share/applications" "/share/xdg-desktop-portal" ];
    programs.niri = {
      enable = true;
      # nixpkgs' own niri (Hydra-cached) instead of niri-flake's niri-unstable, whose recipe
      # still asserts the removed libdisplay-info_0_2. Modules/settings still come from niri-flake.
      package = pkgs.niri;
    };
  };

  flake.modules.homeManager.desktop-environment = { inputs, pkgs, config, osConfig, username, pkgs-unstable, lib, ... }:
  let
    registryPlugins = import "${inputs.dms-plugin-registry}/nix/default.nix" { inherit pkgs; };
  in {
    programs.niri = {
      enable = true;
      package = osConfig.programs.niri.package;

      settings = {
        # Input
        input = {
          # devices
          keyboard = {
            xkb = {
              layout = "us";
              variant = "";
            };
          };
          touchpad = {
            natural-scroll = true;
            scroll-method = "two-finger";
          };
          touch.map-to-output = "eDP-1";

          focus-follows-mouse.enable = true;

          mod-key = "Alt";
        };

        outputs = {
          "eDP-1" = {
            scale = 1.25;
          };
          "DP-3" = {
            scale = 1.25;
            mode = {
              width = 3440;
              height = 1440;
              refresh = 59.973;
            };
          };
          # hot-corners.top-left.enable = true;
          focus-at-start-up.enable = true;
        };

        # Layout
        layout = {
          gaps = 8;
          focus-ring.enable = true;
        };

        # Cursor
        cursor = {
          hide-when-typing = true;
          theme = "Bibata Modern Eyes";
        };

        window-rules = [
          {
            matches = [ { app-id = "^bitwarden$"; } ];
            open-floating = true;
          }
          {
            matches = [
              { title = "^OpenTypeless Capsule$"; }
              { title = "^OpenTypeless Ask$"; }
            ];
            border.enable = false;
            focus-ring.enable = false;
          }
        ];

        # Binds
        binds = with config.lib.niri.actions; {
          "Super+Shift+Slash".action = show-hotkey-overlay;
          "Super+Return".action.spawn = "ghostty";
          "Super+y".action.spawn = [ "dms" "ipc" "call" "plugins" "toggle" "aiAssistant" ];
          "Super+P".action.screenshot = { };
          "Super+Shift+D".action.spawn = [ "voxtype" "record" "toggle" ];
          "XF86NotificationCenter" = {
            action.spawn = [ "voxtype-meeting" ];
            repeat = false;
          };
          "Super+Ctrl+R" = {
            action.spawn = [ "voxtype-meeting" ];
            repeat = false;
          };

          # Display management
          "XF86Display".action.spawn = [
            "sh"
            "-c"
            ''
              if niri msg outputs | grep -qw "DP-3"; then
                niri msg output eDP-1 off
                niri msg output DP-3 on
              else
                niri msg output DP-3 off
                niri msg output eDP-1 on
              fi
            ''
          ];

          # Window management
          "Super+Q".action = close-window;
          "Super+Q".repeat = false;
          "Super+O".action = toggle-overview;
          "Super+O".repeat = false;
          "Super+Left".action = focus-column-left;
          "Super+H".action = focus-column-left;
          "Super+M".action = focus-column-left;
          "Super+Down".action = focus-workspace-down;
          "Super+J".action = focus-workspace-down;
          "Super+N".action = focus-workspace-down;
          "Super+Right".action = focus-column-right;
          "Super+L".action = focus-column-right;
          "Super+I".action = focus-column-right;
          "Super+Up".action = focus-workspace-up;
          "Super+K".action = focus-workspace-up;
          "Super+E".action = focus-workspace-up;
          "Super+Shift+Left".action = move-column-left;
          "Super+Shift+H".action = move-column-left;
          "Super+Shift+M".action = move-column-left;
          "Super+Shift+Down".action = move-window-down;
          "Super+Shift+J".action = move-window-down;
          "Super+Shift+Right".action = move-column-right;
          "Super+Shift+L".action = move-column-right;
          "Super+Shift+I".action = move-column-right;
          "Super+Shift+Up".action = move-window-up;
          "Super+Shift+K".action = move-window-up;

          "Super+F".action = maximize-column;
          "Super+Shift+F".action = fullscreen-window;
          "Super+Ctrl+F".action = expand-column-to-available-width;
          "Super+T".action = toggle-window-floating;

          "Super+U".action.set-window-width = "+10";
          "Super+Equal".action.set-window-width = "+10";
          "Super+Minus".action.set-window-width = "-10";
          "Super+Comma".action.set-window-width = "-10";
        };

        # Startup
        # spawn-at-startup = [
        #   { argv = [ "waybar" ]; }
        # ];

        # Animations
        animations = {
          enable = true;
        };

        # Gestures
        gestures = {
          hot-corners.enable = true;
        };

        # Environment
        environment = {
          QT_QPA_PLATFORM = "wayland";
          GTK_THEME = "Adwaita:dark";
        };
      };
    };
    # systemd.user.services.niri-flake-polkit.enable = false;
    programs.dank-material-shell = {
      enable = true;
      niri = {
        enableKeybinds = true; # Sets static preset keybinds
        enableSpawn = true; # Auto-start DMS with niri, if enabled
      };

      settings = (import ./settings-dms.data { }).settings;
      session = (import ./settings-dms.data { }).session;


      clipboardSettings = {
        maxHistory = 25;
        maxEntrySize = 5242880;
        autoClearDays = 1;
        clearAtStartup = true;
        disabled = false;
        disableHistory = false;
        disablePersist = true;
      };

      plugins = {
        # nord.enable = true;
        # Voxtype recording overlay. Its setup.sh is not run: the Cava config below replaces it.
        # setup.sh also adds a voxtype post_process hook for the transcript text, which is off here.
        voxtypeActivityOverlay = {
          enable = true;
          # Show only the bars and the spinner, not the transcribed text afterwards.
          settings.showTranscriptText = false;
          # The plugin has no position setting: patch the pill and transcript to the top of the
          # screen, under the bar (exclusiveZone 0 keeps it out of the bar's zone).
          src = lib.mkForce (registryPlugins.voxtypeActivityOverlay.overrideAttrs (old: {
            postInstall = (old.postInstall or "") + ''
              substituteInPlace $out/DmsVoxtypeActivityOverlay.qml \
                --replace-fail 'bottom: true' 'top: true' \
                --replace-fail 'margins.bottom: 0' 'margins.top: 0' \
                --replace-fail 'anchors.bottom: pill.top' 'anchors.top: pill.bottom' \
                --replace-fail 'anchors.bottomMargin: Theme.spacingS' 'anchors.topMargin: Theme.spacingS' \
                --replace-fail 'anchors.bottom: parent.bottom' 'anchors.top: parent.top' \
                --replace-fail 'anchors.bottomMargin: Theme.spacingM' 'anchors.topMargin: Theme.spacingM'
            '';
          }));
        };
        # Tailscale/Headscale widget: switch between the Headscale and hosted tailnets.
        # Needs `--operator` (modules/system/networking/tailscale.n.nix) to work without root.
        dankscale = {
          enable = true;
          # Don't save incoming Taildrop files without asking.
          settings.autoAccept = false;
        };
        aiAssistant = {
          enable = true;

          settings = {
            providers = {
              custom = {
                baseUrl = "https://llama.fedeizzo.dev/v1";
                model = "qwen36-27b-realtime";
                apiKey = "placeholder";
                saveApiKey = false;
                apiKeyEnvVar = "";
                temperature = 0.7;
                maxTokens = 32768;
                timeout = 120;
              };
            };
            provider = "custom";
            baseUrl = "https://llama.fedeizzo.dev/v1";
            model = "qwen36-27b-realtime";
            apiKey = "";
            saveApiKey = false;
            apiKeyEnvVar = "";
            temperature = 0.7;
            maxTokens = 32768;
            timeout = 30;
            geminiWebSearch = false;
          };
        };
      };
    };

    # plugin dependencies
    home.packages = with pkgs; [
      wl-clipboard
      cava
    ];
    xdg.configFile."cava/dms-voxtype-activity-overlay.ini".source =
      "${config.programs.dank-material-shell.plugins.voxtypeActivityOverlay.src}/config/cava/dms-voxtype-activity-overlay.ini";
  };
}
