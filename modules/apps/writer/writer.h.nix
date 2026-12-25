# User interactions:
# - Tap right Ctrl (or press Super+D) to start dictating, do it again to stop (it stops by itself
#   after 5 minutes).
# - Press Esc to cancel: nothing is typed. The overlay holds the keyboard until the text is typed.
# - While recording, an overlay at the top of the screen, above all windows, shows the microphone
#   spectrum and a preview of the transcript as you speak.
# - After stopping, the whole recording is transcribed again and typed into the focused window
#   (copied to the clipboard if typing fails).
let
  libraries = pkgs: [ pkgs.gtk4 pkgs.gtk4-layer-shell pkgs.aws-lc ]; # aws-lc: TLS, instead of compiling a bundled copy
  runtimeDeps = pkgs: [ pkgs.pipewire pkgs.wtype pkgs.wl-clipboard ];
  mkWriter = pkgs: pkgs.rustPlatform.buildRustPackage {
    pname = "writer";
    version = "0.1.0";
    src = pkgs.lib.fileset.toSource {
      root = ./.;
      fileset = pkgs.lib.fileset.unions [ ./Cargo.toml ./Cargo.lock ./src ];
    };
    cargoLock.lockFile = ./Cargo.lock;
    nativeBuildInputs = [ pkgs.pkg-config pkgs.wrapGAppsHook4 ];
    buildInputs = libraries pkgs;
    preFixup = ''
      gappsWrapperArgs+=(--prefix PATH : ${pkgs.lib.makeBinPath (runtimeDeps pkgs)})
    '';
    meta.mainProgram = "writer";
  };
in {
  # Lets `cargo run` work in the default devshell, which does not run the nixpkgs setup hooks that
  # find libraries.
  perSystem = { pkgs, lib, ... }: {
    devshells.default = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
      packages = [ pkgs.pkg-config ] ++ runtimeDeps pkgs;
      env = [
        {
          name = "PKG_CONFIG_PATH";
          value = lib.concatMapStringsSep ":" (dir: lib.makeSearchPathOutput "dev" dir (lib.closePropagation (libraries pkgs)))
            [ "lib/pkgconfig" "share/pkgconfig" ];
        }
      ];
    };
  };

  flake.modules.homeManager.writer = { pkgs, lib, ... }: let
    writer = mkWriter pkgs;
    # ~/.config/writer/config.toml. All keys and their defaults: src/config.rs.
    settings = {
      url = "https://llama.fedeizzo.dev/v1";
      model = "qwen3-asr"; # lfm3-audio-asr-gpu invents words when the microphone picks up noise
      max_duration_secs = 300;
      overlay = {
        margin_top = 12;
        font_size = 17;
        linger_ms = 1500;
        background = "rgba(20, 20, 24, 0.92)";
        text_color = "#f2f2f2";
        bar_color = "#8ab4f8";
      };
    };
  in {
    home.packages = [ writer ];
    xdg.configFile."writer/config.toml".source =
      (pkgs.formats.toml { }).generate "writer-config.toml" settings;
    # keyd turns a tap of right Ctrl into F19 (x1-nano hardware.n.nix).
    programs.niri.settings.binds = lib.genAttrs [ "F19" "Super+D" ] (_: {
      action.spawn = [ (lib.getExe writer) ];
      repeat = false;
    });
  };
}
