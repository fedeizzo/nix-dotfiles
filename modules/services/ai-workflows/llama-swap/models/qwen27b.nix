# Qwen3.8-27B (UD-Q4_K_XL) with DFlash-2 speculative decoding, served by gufo.
let
  context = 256000;
in
{
  chatModels."qwen3.8-27b" = {
    inherit context;
    hosts = [ "homelab" "forge" "kronos" ];
    efforts = { high = "xhigh"; max = "xhigh"; };
  };

  flake.modules.nixos.llama-swap-qwen27b = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoQwen27 = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "llm";

        model = "${modelsDir}/qwen27-q4/Qwen3.8-27B-UD-Q4_K_XL.gguf";
        dflashModel = "${modelsDir}/qwen27-q4/Qwen3.8-27B-DFlash2-Q4_K_M.gguf";
        host = "0.0.0.0";
        port = "\${PORT}";

        # Server
        sessions = 8;
        # maxConnections = 16;
        # maxRequestBytes = 8388608;
        # verbose = false;

        # Model
        servedModelName = "qwen3.8-27b";
        inherit context;

        # Speculative Decoding (DFlash-2)
        speculative = "dflash2";

        # Scheduling
        maxPending = 16;
        maxPendingPerClient = 4;
        requestTimeoutMs = 0;
        maxOutputBytes = 1048576;
        maxBufferedOutputBytes = 65536;
        maxBufferedOutputTotal = 262144;

        # Sampling — Qwen3.8 official thinking-mode preset
        temperature = 0.8;
        maxTokens = 8192;
        topP = 0.95;
        topK = 20;
        minP = 0.0;
        minKeep = 0;
        seed = -1;
        repeatPenalty = 1.0;
        repeatLastN = 64;
        frequencyPenalty = 0.0;
        presencePenalty = 0.0;

        # Reasoning
        think = "on";
        reasoningEffort = "medium";
        preserveThinking = "auto";

        # Cache
        # cacheDisk = "/var/cache/gufo";
        # cacheDiskBytes = 4294967296;
        # cacheDiskStagingBytes = 536870912;
        extraArgs = [
          "--cache-ram-reserve-bytes" "5368709120" # prompt cache may use all free RAM but 5 GiB
          "--served-model-name"
          "qwen3.8-27b-nothink"
          "--served-model-name"
          "forge/qwen3.8-27b"
          # llama-swap forwards the alias below unchanged
          "--served-model-name"
          "Qwen3.8-27B"
        ];
      };
    in
    {
      services.gufo-model-sync.models = [ "qwen27-q4" ];
      services.llama-swap.settings.models."qwen3.8-27b" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoQwen27}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 56; # GiB of unified memory for the llama-swap capacity router: measured 33.6 GiB loaded + 71.6 KiB/token x 256000 context
        evict_cost = 5; # higher keeps it loaded over cheaper-to-reload models
        ttl = 600; # Unload after 10 minutes idle.
        timeouts.responseHeader = 600;
        aliases = [ "Qwen3.8-27B" ];
        filters.setParamsByID."qwen3.8-27b-nothink".chat_template_kwargs.enable_thinking = false;
      };
    };
}
