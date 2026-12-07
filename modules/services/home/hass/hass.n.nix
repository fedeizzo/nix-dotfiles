{
  flake.modules.nixos.hass = { pkgs, pkgs-unstable, config, inputs, ... }:
  let
    trmnlImage = pkgs.dockerTools.buildImage {
      name = "custom-laravel";
      tag = "latest";
      fromImage = "ghcr.io/usetrmnl/byos_laravel:latest";
      config = {
        User = "82:82";
      };
    };
  in
  {
    services = {
      home-assistant = {
        enable = true;
        configDir = "/var/lib/hass";
        openFirewall = true;
        configWritable = false;
        extraComponents = [
          "met"
          "default_config"
          "esphome"
          "homeassistant_hardware"
          "my"
          "mqtt"
          "ffmpeg"
          "onvif" # camera
          "freebox" # router
          "prometheus"
          "http"
          "tile"
        ];
        extraPackages = python3Packages: with python3Packages; [
          zlib-ng
          zha
        ];
        customComponents = with pkgs; [
          pkgs-unstable.home-assistant-custom-components.garmin_connect
          (pkgs.python314Packages.callPackage ({ buildHomeAssistantComponent, fetchFromGitHub, cloudscraper, beautifulsoup4, ... }:
            buildHomeAssistantComponent rec {
              owner = "greghesp";
              domain = "bambu_lab";
              version = "2.1.17";
              src = fetchFromGitHub { inherit owner; repo = "ha-bambulab"; tag = "v${version}"; hash = "sha256-6yKwPZcp29BAlOcqN1n+rSEkohuVgwa7xJW4H/5MsxM="; };
              dependencies = [ cloudscraper beautifulsoup4 ];
            }) { })
          (pkgs.python314Packages.callPackage ({ buildHomeAssistantComponent, fetchFromGitHub, ... }:
            buildHomeAssistantComponent rec {
              owner = "cavefire";
              domain = "openid";
              version = "1.1.8";
              src = fetchFromGitHub { inherit owner; repo = "hass-${domain}"; tag = "${version}"; hash = "sha256-aHb/zXi+p/hWcOtoZ8orF/MmPQrSqidk2mtPqxc9o8I="; };
              dependencies = [ ];
            }) { })

          # inputs.climbing-lab.packages.${pkgs.stdenv.hostPlatform.system}.homeassistant-component
        ];
        customLovelaceModules = with pkgs; [
          home-assistant-custom-lovelace-modules.zigbee2mqtt-networkmap
          home-assistant-custom-lovelace-modules.weather-card
          home-assistant-custom-lovelace-modules.sankey-chart
          home-assistant-custom-lovelace-modules.mushroom
          home-assistant-custom-lovelace-modules.mini-graph-card
          home-assistant-custom-lovelace-modules.bubble-card
          home-assistant-custom-lovelace-modules.button-card
          # (pkgs.callPackage ./custom-lovelace-modules/config-template-card.nix { })
          (pkgs.callPackage ({ stdenvNoCC, fetchFromGitHub, ... }:
            stdenvNoCC.mkDerivation rec {
              pname = "custom-ui";
              version = "20240118";
              src = fetchFromGitHub { owner = "Mariusthvdb"; repo = pname; rev = version; sha256 = "sha256-s8vNY19kvEyhhb9OUjXGGieAcRQg2lDMWl4WEIGNxhY="; };
              dontBuild = true;
              installPhase = "mkdir $out; cp -v custom-ui.js $out/\${pname}.js";
            }) { })
          # (pkgs.callPackage ./custom-lovelace-modules/font-awesome.nix { })
          # (pkgs.callPackage ./custom-lovelace-modules/hui-element.nix { })
          # (pkgs.callPackage ./custom-lovelace-modules/lovelace-layout-card.nix { })
        ];

        config = {
          homeassistant = {
            latitude = "!secret latitude";
            longitude = "!secret longitude";
            name = "Home";
            temperature_unit = "C";
            time_zone = "Europe/Paris";
            unit_system = "metric";
          };

          http = {
            server_port = 8123;
            server_host = [ "::1" ];
            ip_ban_enabled = true;
            login_attempts_threshold = 5;
            use_x_forwarded_for = true;
            trusted_proxies = [ "::1" ];
          };

          prometheus = {
            namespace = "hass";
          };

          network = { };
          dhcp = { };

          default_config = { };

          "automation ui" = "!include automations.yaml";
          # "scene" = "!include scenes.yaml";

          openid = {
            block_login = true;
            client_id = "!secret openid_client_id";
            client_secret = "!secret openid_client_secret";
            configure_url = "https://auth.fedeizzo.dev/application/o/home-assistant/.well-known/openid-configuration"; # Replace with your Identity Provider's URL
            username_field = "preferred_username"; # Adjust based on your IdP's user info response
            scope = "openid profile email";
            # trusted_ips = # List of CIDR blocks that are not affected by block_login;
            #    - "192.168.2.0/24"
            #    - "192.168.2.5/32"
            #    - "10.0.0.0/8"
            openid_text = "Login with Authentik"; # Text to display on the login page;
            # create_user = true; # Automatically create users on first login;
          };
        };
        lovelaceConfig = { };
      };

      zigbee2mqtt = {
        enable = true;
        dataDir = "/var/lib/zigbee2mqtt";

        settings = {
          # homeassistant = config.services.home-assistant.enable; # removed after 25.11
          permit_join = false;
          serial = {
            adapter = "ember";
            port = "/dev/ttyUSB0";
          };

          mqtt = {
            server = "mqtt://localhost:1883";
          };

          frontend = {
            enabled = true;
            port = 34596;
          };

          devices = {
            "0x2c1165fffe7db3ac" = {
              friendly_name = "Air purifier";
              description = "STARKVIND Air purifier";
            };
            "0x8c65a3fffef2d632" = {
              friendly_name = "Air Quality Sensor";
              description = "VINDSTYRKA Air quality and humidity sensor (E2112)";
            };
            "0x94a081fffe5d8405" = {
              friendly_name = "3D printer plug";
              description = "INSPELNING Smart Plug (E2206)";
            };
            "0x94a081fffe5ec630" = {
              friendly_name = "Router and homelab plug";
              description = "INSPELNING Smart Plug (E2206)";
            };
            "0x94a081fffe5eb2ee" = {
              friendly_name = "IP Camera plug";
              description = "INSPELNING Smart Plug (E2206)";
            };
            "0x00158d008b3b6a70" = {
              friendly_name = "Door entrance sensor";
              description = "Aqara MCCGQ11LM";
            };
            "0x0017880108d0bb7c" = {
              friendly_name = "Hue White Ambiance GU10 Bulb 1";
              description = "Philips Hue White Ambiance GU10 with Bluetooth";
            };
            "0x0017880108cc00d5" = {
              friendly_name = "Hue White Ambiance GU10 Bulb 2";
              description = "Philips Hue White Ambiance GU10 with Bluetooth";
            };
            "0x0017880108d0b93f" = {
              friendly_name = "Hue White Ambiance GU10 Bulb 3";
              description = "Philips Hue White Ambiance GU10 with Bluetooth";
            };
            "0xe8f60afffe616044" = {
              friendly_name = "Power coord homelab";
              description = "Shelly Power Strip 4 Gen4";
            };
          };
        };
      };

      mosquitto = {
        enable = true;
        listeners = [
          {
            acl = [ "pattern readwrite #" ];
            omitPasswordAuth = true;
            settings.allow_anonymous = true;
          }
        ];
      };
    };

    fi.services = [
      {
        name = "homeassistant";
        subdomain = "hass";
        port = config.services.home-assistant.config.http.server_port;
        dashboardSection = "Management";
        dashboardIcon = "home-assistant";
        toPersist = [
          {
            directory = config.services.home-assistant.configDir;
            user = "hass";
            group = "hass";
            mode = "u=rwx,g=,o=";
          }
          {
            directory = config.services.mosquitto.dataDir;
            user = "mosquitto";
            group = "mosquitto";
            mode = "u=rwx,g=,o=";
          }
          {
            directory = config.services.zigbee2mqtt.dataDir;
            user = "zigbee2mqtt";
            group = "zigbee2mqtt";
            mode = "u=rwx,g=,o=";
          }
        ];
        toBackup = [
          "/persist${config.services.home-assistant.configDir}"
          "/persist${config.services.mosquitto.dataDir}"
          "/persist${config.services.zigbee2mqtt.dataDir}"
        ];
      }
    ];

    users.groups.hass.gid = 286;
    users.groups.mosquitto.gid = 246;
    users.groups.zigbee2mqtt.gid = 317;
  };
}
