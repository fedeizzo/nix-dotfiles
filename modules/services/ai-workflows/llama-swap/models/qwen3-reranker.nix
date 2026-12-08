# Qwen3-Reranker 0.6B (`qwen3-reranker` provider, `gufo serve rerank`).
# /v1/rerank for text query/document pairs (BF16 safetensors checkpoint).
# Weights: gufo model `qwen3-reranker-0.6b`, synced by gufo-model-sync.
{
  flake.modules.nixos.llama-swap-qwen3-reranker = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoReranker = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "rerank";
        provider = "qwen3-reranker";

        model = "${modelsDir}/qwen3-reranker-0.6b";
        # Must equal the llama-swap key: llama-swap rewrites the request model to
        # it and gufo answers 404 model_not_found for any other name.
        servedModelName = "qwen3-reranker-0.6b";

        host = "0.0.0.0";
        port = "\${PORT}";
        maxRequestBytes = 33554432;
      };
    in
    {
      services.gufo-model-sync.models = [ "qwen3-reranker-0.6b" ];
      services.llama-swap.settings.models."qwen3-reranker-0.6b" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoReranker}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 2; # GiB of unified memory for the llama-swap capacity router: measured 1.8 GiB
        ttl = 120; # Unload after 2 minutes idle; fast to reload.
        timeouts.responseHeader = 600;
        aliases = [ ];
      };
    };
}
