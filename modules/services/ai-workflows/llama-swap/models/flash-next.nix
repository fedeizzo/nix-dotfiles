# Qwen3.8-Flash-Next with DFlash-2 speculative decoding, served by gufo.
# Vision: image input via the BF16 projector.
# Weights: gufo model `flash-next-q4`, synced by gufo-model-sync.
let
  context = 260000;
in
{
  chatModels."qwen-flash" = {
    inherit context;
    hosts = [ "homelab" "forge" "kronos" ];
    images = true;
    efforts = { high = "xhigh"; max = "xhigh"; };
  };

  flake.modules.nixos.llama-swap-flash-next = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      gufoQwenNext = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "llm";
        model = "${modelsDir}/flash-next-q4/UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00001-of-00004.gguf";
        host = "0.0.0.0";
        port = "\${PORT}";
        verbose = false;

        # Requests run serially on this model (no batching plan); each session
        # holds its own state (~24 KiB/token of context).
        sessions = 8;

        servedModelName = "qwen-flash";
        inherit context;
        # DFlash-2 (incoai drafter): faster than the built-in MTP head.
        speculative = "dflash2";
        dflashModel = "${modelsDir}/flash-next-q4/Qwen3.8-Flash-Next-DFlash2-Q4_K_M.gguf";
        # draftTokens = 3;

        maxPending = 16;
        maxPendingPerClient = 4;
        requestTimeoutMs = 0;
        maxOutputBytes = 1048576;
        maxBufferedOutputBytes = 65536;
        maxBufferedOutputTotal = 262144;

        temperature = 1.0;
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

        # Prompt-end snapshots (~50 KiB/token + 111 MiB): a 100k prompt is
        # ~5 GiB, so 32 GiB holds about six long conversations. Staging must
        # fit one whole payload; 8 GiB covers prompts up to ~160k tokens.
        # cacheDisk = "/var/cache/llama-swap/gufo-qwen-flash";
        # cacheDiskBytes = 34359738368;       # 32 GiB
        # cacheDiskStagingBytes = 8589934592; # 8 GiB
        extraArgs = [
          "--cache-ram-reserve-bytes" "5368709120" # prompt cache may use all free RAM but 5 GiB
          "--served-model-name"
          "forge/qwen-flash"
          # Vision projector; gufo auto-detects it beside the backbone, pass
          # it explicitly so a missing file fails fast at startup.
          "--mmproj"
          "${modelsDir}/flash-next-q4/mmproj-BF16.gguf"
        ];
      };
    in
    {
      services.gufo-model-sync.models = [ "flash-next-q4" ];
      services.llama-swap.settings.models."qwen-flash" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoQwenNext}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 104; # GiB of unified memory for the llama-swap capacity router: measured 98.7 GiB with a 100k-token prompt, context reserved at start; +5% so it fits homelab
        evict_cost = 20; # higher keeps it loaded over cheaper-to-reload models
        ttl = 600; # Unload after 10 minutes idle.
        timeouts.responseHeader = 600;
        aliases = [ ];
      };
    };
}
