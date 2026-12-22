# User interactions:
# - Tap right Ctrl to start dictating, tap it again to type the text (up to 5 minutes).
# - Press Super+Shift+D to toggle dictation recording.
# - Press XF86NotificationCenter or Super+Ctrl+R to toggle a microphone meeting and save Markdown in ~/Documents/Meetings/.
# - While recording, the DMS activity overlay (top of the screen) shows live microphone bars and a cancel button, then a spinner while transcribing.
# - Click "Copy path" in the saved-transcript notification to copy its full file path.
# - Click "Copy text" in the saved-transcript notification to copy its Markdown contents.
{
  flake-file.inputs.voxtype.url = "github:peteonrails/voxtype/v1.1.1-rc4";

  flake.modules.homeManager.voxtype = { config, pkgs, inputs, lib, ... }: let
    meetingToggle = pkgs.writeShellApplication {
      name = "voxtype-meeting";
      runtimeInputs = [ config.programs.voxtype.package pkgs.libnotify pkgs.wl-clipboard ];
      text = ''
        exec ${pkgs.python3}/bin/python3 ${./voxtype-meeting.py} ${lib.escapeShellArg "${config.home.homeDirectory}/Documents/Meetings"}
      '';
    };
  in {
    imports = [
      inputs.voxtype.homeManagerModules.default
    ];
    home.packages = [ meetingToggle ];

    programs.voxtype = {
      enable = true;
      package = pkgs.voxtype; # nixpkgs build: cached on cache.nixos.org
      service.enable = true;
      settings = {
        # Maximum push-to-talk/toggle recording length; increase for longer dictation.
        audio.max_duration_secs = 300;
        # Recording feedback is provided by the DMS activity overlay plugin.
        osd.enabled = false;
        hotkey = {
          enabled = true;
          # Tap right Ctrl alone to start recording, tap it again to stop.
          # keyd passes right Ctrl through as itself (x1-nano hardware.n.nix), so left Ctrl
          # and Caps Lock, which keyd turn into LEFTCTRL, don't start a recording.
          key = "RIGHTCTRL";
          modifiers = [ ];
          mode = "toggle";
        };
        whisper = {
          mode = "remote";
          remote_endpoint = "https://llama.fedeizzo.dev";
          remote_model = "lfm3-audio-asr";
          model = "lfm3-audio-asr";
        };
        meeting = {
          enabled = true;
          storage_path = "auto";
          chunk_duration_secs = 30;
          retain_audio = false;
          audio = {
            mic_device = "default";
            loopback_device = "disabled";
            echo_cancel = "disabled";
          };
          # A single microphone cannot distinguish people by audio source.
          diarization.enabled = false;
          summary.backend = "disabled";
        };
        output = {
          mode = "type";
          fallback_to_clipboard = true;

          notification = {
            on_recording_start = false;
            on_recording_stop = false;
            on_transcription = false;
          };
        };
        text = {
          spoken_punctuation = true;
          replacements = { "vox type" = "voxtype"; };
        };
      };
    };
  };
}
