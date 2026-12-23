# DeepSeek-V4.1-Flash (UD-IQ2_XXS) with DSpark speculative decoding, served by gufo.
# Routed experts stream from the SSD; forge and kronos only.
let
  context = 131072;
in
{
  chatModels."ds4.1" = {
    inherit context;
    hosts = [ "forge" "kronos" ];
    images = true;
    efforts = { xhigh = "high"; max = "high"; };
  };

  flake.modules.nixos.llama-swap-ds41 = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoDs41 = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "llm";

        # First shard; gufo finds the others.
        model = "${modelsDir}/deepseek41/UD-IQ2_XXS/DeepSeek-V4.1-Flash-1214-UD-IQ2_XXS-00001-of-00006.gguf";
        host = "0.0.0.0";
        port = "\${PORT}";

        # Server
        # DS4 batches up to 8 sessions. DSpark per-user gain: C2 ~1.8x, C4 ~1.35x,
        # C6+ ~none. Use 1 for solo, 2 for shared.
        sessions = 8;
        # maxConnections = 16;
        # maxRequestBytes = 8388608;
        # verbose = false;

        # Model
        servedModelName = "ds4.1";
        inherit context;
        # sampled requests fall back to autoregressive decode. See gufo#232.
        speculative = "dspark";
        dsparkModel = "${modelsDir}/deepseek41/DeepSeek-V4.1-Flash-1214-DSpark-draft-Q2K-Q4K.gguf";
        # draftTokens = 3;  # optional ceiling; model-owned adaptive width otherwise

        # Scheduling (all defaults)
        maxPending = 16;
        maxPendingPerClient = 4;
        requestTimeoutMs = 0;
        maxOutputBytes = 1048576;
        maxBufferedOutputBytes = 65536;
        maxBufferedOutputTotal = 262144;

        # Sampling
        temperature = 0.0; # 0.0 to get DSpark on default requests
        maxTokens = 8192;
        topP = 0.95;
        topK = 0;
        minP = 0.0;
        minKeep = 0;
        seed = -1;
        repeatPenalty = 1.0;
        repeatLastN = 64;
        frequencyPenalty = 0.0;
        presencePenalty = 0.0;

        # Cache
        cacheDisk = "/var/cache/llama-swap/gufo-ds41";
        cacheDiskBytes = 4294967296;
        cacheDiskStagingBytes = 536870912;

        # Image input
        extraArgs = [
          "--mmproj" "${modelsDir}/deepseek41/mmproj-BF16.gguf"
          "--cache-ram-reserve-bytes" "5368709120" # prompt cache may use all free RAM but 5 GiB
        ];
      };
    in
    {
      services.gufo-model-sync.models = [ "deepseek41" ];
      services.llama-swap.settings.models."ds4.1" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoDs41}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 100; # GiB of unified memory for the llama-swap capacity router: policy, not measured: the expert cache fills whatever is free (165 GiB alone on kronos)
        evict_cost = 50; # higher keeps it loaded over cheaper-to-reload models
        ttl = 1800; # Unload after 30 minutes idle; reloading takes ~4 minutes.
        timeouts.responseHeader = 600;
        aliases = [ ];
      };
    };
}
