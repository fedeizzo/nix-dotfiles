# EmbeddingGemma 2 (`embeddinggemma-2` provider, `gufo serve embedding`).
# /v1/embeddings for text, image and audio inputs (BF16 safetensors checkpoint).
# Weights: gufo model `embeddinggemma-2`, synced by gufo-model-sync.
{
  flake.modules.nixos.llama-swap-embeddinggemma-2 = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoEmbedding = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "embedding";
        provider = "embeddinggemma-2";

        model = "${modelsDir}/embeddinggemma-2";
        servedModelName = "embeddinggemma-2";

        host = "0.0.0.0";
        port = "\${PORT}";
        maxRequestBytes = 33554432;
        # NOTE: Do NOT add a second `--served-model-name forge/...` here (as the
        # chat models do). gufo's /v1/embeddings handler validates the request
        # `model` field against its served-model-name, and llama-swap rewrites
        # every proxied request's model to the config key
        # ("embeddinggemma-2"). A second flag overrides the first (last wins)
        # and the backend would reject every proxied request with 400.
      };
    in
    {
      services.gufo-model-sync.models = [ "embeddinggemma-2" ];
      services.llama-swap.settings.models."embeddinggemma-2" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoEmbedding}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 2; # GiB of unified memory for the llama-swap capacity router: measured 1.4 GiB
        ttl = 120; # Unload after 2 minutes idle; fast to reload.
        timeouts.responseHeader = 600;
        aliases = [ ];
      };
    };
}
