# Clef-2 decisions (Cloudflare, Qwen4-35B-A3B backbone, Q8_0): noul/choice/score questions over
# text and images without generating text. Served by `gufo serve decision`; forge and kronos only.
# Weights: gufo model `clef-2-q8` (49 GB), synced by gufo-model-sync.
# https://gufo.blog/docs/0.46.0/models/clef-2
let
  context = 16384; # gufo's default for the model; a longer state is cut at its end without an error
in
{
  decisionModels."clef-2" = {
    inherit context;
    hosts = [ "forge" "kronos" ];
  };

  flake.modules.nixos.llama-swap-clef-2 = { inputs, pkgs, config, ... }:
    let
      modelDir = "${config.services.gufo-model-sync.directory}/clef-2-q8";
      gufoClef2 = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "decision";

        model = "${modelDir}/Clef-2-Q8_0.gguf";
        servedModelName = "clef-2";
        inherit context;
        host = "0.0.0.0";
        port = "\${PORT}";

        # Image input
        extraArgs = [ "--mmproj" "${modelDir}/mmproj-Clef-2-BF16.gguf" ];
      };
    in
    {
      services.gufo-model-sync.models = [ "clef-2-q8" ];
      services.llama-swap.settings.models."clef-2" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoClef2}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 44; # GiB of unified memory for the llama-swap capacity router: gufo's benchmark peaks at 39.7 GiB, plus 10%
        ttl = 600; # Unload after 10 minutes idle; loading takes about 10 seconds.
        timeouts.responseHeader = 600;
      };
    };
}
