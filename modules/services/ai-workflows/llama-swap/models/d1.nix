# d1-Omni-2B decisions (`d1` provider): noul/choice/score/box questions over
# text, images and audio without generating text. Served by `gufo serve decision`.
# Weights: gufo model `d1-omni-2b`, synced by gufo-model-sync.
{
  decisionModels."d1" = {
    hosts = [ "homelab" "forge" "kronos" ];
    context = 16384;
  };

  flake.modules.nixos.llama-swap-d1 = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoD1 = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        gufoPackage = pkgs.gufo-lfm3;
        modality = "decision";
        provider = "d1";

        model = "${modelsDir}/d1-omni-2b/d1-Omni-2B-Q8_0.gguf";
        servedModelName = "d1";
        context = 16384; # default 8192; the extension rejects more (d1/runner.cpp). Hindsight sizes its decision requests to 12000 tokens
        host = "0.0.0.0";
        port = "\${PORT}";

        extraArgs = [
          "--mmproj"
          "${modelsDir}/d1-omni-2b/mmproj-d1-Omni-2B-BF16.gguf"
          "--served-model-name"
          "forge/d1"
        ];
      };
    in
    {
      imports = [ inputs.self.modules.nixos.llama-swap-gufo-lfm3 ];
      services.gufo-model-sync.models = [ "d1-omni-2b" ];
      services.llama-swap.settings.models."d1" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoD1}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 4; # GiB of unified memory for the llama-swap capacity router: measured 3.0 GiB
        ttl = 600; # Unload after 10 minutes idle.
        timeouts.responseHeader = 600;
        aliases = [ "jev-latest" ]; # the only classifier ID Pi Roam lets us point here (pi-roam.n.nix)
        useModelName = "d1"; # gufo refuses names it doesn't serve
      };
    };
}
