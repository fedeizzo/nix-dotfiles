{
  # nixos-hardware also declared in framework-desktop/system/hardware.n.nix — flake-file merges them
  flake-file.inputs.nixos-hardware.url = "github:NixOS/nixos-hardware/master";

  flake.modules.nixos.x1-nano = { inputs, pkgs, ... }: {
    hardware = {
      trackpoint = {
        enable = true;
        speed = 200;
        sensitivity = 200;
        emulateWheel = true;
      };
      cpu.intel.updateMicrocode = true;
      i2c.enable = true; # external monitor control
      uinput.enable = true;
      logitech = {
        wireless.enable = true;
        wireless.enableGraphical = true;
      };
      graphics = {
        extraPackages = [
          pkgs.intel-media-driver
          pkgs.libva-vdpau-driver
          pkgs.libvdpau-va-gl
        ];
      };
    };

    environment.sessionVariables = { LIBVA_DRIVER_NAME = "iHD"; }; # Force intel-media-driver

    powerManagement.powertop.enable = true;
    powerManagement.cpuFreqGovernor = "powersave";
    zramSwap.enable = true;

    # Prevent audio startup delay caused by codec power saving (ALC287)
    boot.extraModprobeConfig = ''
      options snd_hda_intel power_save=0 power_save_controller=N
    '';

    # https://nicholaslyz.com/blog/2024/04/29/how-to-undervolt-a-laptop-with-nixos/
    # services.undervolt = {
    #   enable = true;
    #   coreOffset = -90;
    #   uncoreOffset = -90;
    #   gpuOffset = -70;
    #   turbo = 0; # enabled
    #   p1.limit = 20;
    #   p1.window = 20;
    #   p2.limit = 40;
    #   p2.window = 10;
    # };

    systemd.services = {
      hdaverb-jack-fix-boot = {
        description = "Thinkpad X1 Nano: Fix crackly audio with headphones";
        wantedBy = [ "multi-user.target" ];
        after = [ "sys-devices-pci0000:00-0000:00:1f.3-skl_hda_dsp_generic-sound-card0-controlC0.device" ];
        requires = [ "sys-devices-pci0000:00-0000:00:1f.3-skl_hda_dsp_generic-sound-card0-controlC0.device" ];
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${pkgs.alsa-tools}/bin/hda-verb /dev/snd/hwC0D0 0x1d SET_PIN_WIDGET_CONTROL 0x0";
        };
      };
      hdaverb-jack-fix-resume = {
        description = "Thinkpad X1 Nano: Fix crackly audio with headphones";
        wantedBy = [ "post-resume.target" ];
        after = [ "sys-devices-pci0000:00-0000:00:1f.3-skl_hda_dsp_generic-sound-card0-controlC0.device" "post-resume.target" ];
        requires = [ "sys-devices-pci0000:00-0000:00:1f.3-skl_hda_dsp_generic-sound-card0-controlC0.device" ];
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${pkgs.alsa-tools}/bin/hda-verb /dev/snd/hwC0D0 0x1d SET_PIN_WIDGET_CONTROL 0x0";
        };
      };
    };

    services = {
      keyd = {
        enable = true;
        keyboards = {
          default = {
            ids = [ "0001:0001" ];
            settings = {
              main = {
                capslock = "overload(control, leftcontrol)";
                leftcontrol = "capslock";
                # keyd sends both Ctrl keys as LEFTCTRL by default; keep right Ctrl distinct so
                # voxtype can use it alone for push-to-talk (modules/apps/voxtype.h.nix).
                rightcontrol = "rightcontrol";
              };
            };
          };
        };
      };
      fprintd.enable = false;
      # open-fprintd.enable = true;
      # python-validity.enable = true;
    };

    security.pam.services = {
      doas.fprintAuth = false;
    };

    imports = [
      inputs.nixos-hardware.nixosModules.lenovo-thinkpad-x1-nano
    ];
  };
}
