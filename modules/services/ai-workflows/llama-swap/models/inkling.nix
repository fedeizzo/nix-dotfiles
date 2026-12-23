# Inkling 2 Mini (UD-Q4_K_XL, 26B MoE, text + images) with DFlash-2 speculative
# decoding, served by gufo.
let
  context = 262144;
in
{
  chatModels."inkling-2-mini" = {
    inherit context;
    hosts = [ "homelab" ]; # not in the forge and kronos peer lists
    images = true;
  };

  flake.modules.nixos.llama-swap-inkling = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoInkling = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "llm";

        model = "${modelsDir}/inkling-2-mini/Inkling-2-Mini-UD-Q4_K_XL.gguf";
        dflashModel = "${modelsDir}/inkling-2-mini/Inkling-2-Mini-DFlash2-Q4_K_M.gguf";
        host = "0.0.0.0";
        port = "\${PORT}";

        # Model
        servedModelName = "inkling-2-mini";
        # Native context is 1,048,576; full-attention state takes 32 KiB per token.
        inherit context;

        # Speculative Decoding (DFlash-2)
        speculative = "dflash2";

        # Scheduling
        sessions = 8;
        maxPending = 16;
        maxPendingPerClient = 4;
        requestTimeoutMs = 0;

        # Sampling: upstream generation_config defaults (temperature 1, no truncation).
        maxTokens = 8192;

        # Image input
        extraArgs = [
          "--mmproj" "${modelsDir}/inkling-2-mini/mmproj-BF16.gguf"
          "--cache-ram-reserve-bytes" "5368709120" # prompt cache may use all free RAM but 5 GiB
        ];
      };
    in
    {
      services.gufo-model-sync.models = [ "inkling-2-mini" ];
      services.llama-swap.settings.models."inkling-2-mini" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoInkling}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 46; # GiB of unified memory for the llama-swap capacity router: measured 34 GiB loaded + 32.6 KiB/token x 262144 context
        evict_cost = 5; # higher keeps it loaded over cheaper-to-reload models
        ttl = 600; # Unload after 10 minutes idle.
        timeouts.responseHeader = 600;
        aliases = [ ];
      };
    };
}
