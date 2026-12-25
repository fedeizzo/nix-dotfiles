# NemoChonk Nano 95B-A7B (UD-Q4_K_XL) with its MTP drafter, served by gufo.
# About 57 GB of weights; forge and kronos only.
let
  context = 409600; # leaves room for qwen4 Q4 on kronos (see qwen4.nix)
in
{
  chatModels."nemochonk-nano" = {
    inherit context;
    hosts = [ "forge" "kronos" ];
    images = true;
  };

  flake.modules.nixos.llama-swap-nemochonk = { inputs, pkgs, config, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;
      modelDir = "${modelsDir}/nemochonk-nano-95b-a7b-q4";
      gufoNemochonk = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
        modality = "llm";

        # First shard; gufo finds the other.
        model = "${modelDir}/UD-Q4_K_XL/NemoChonk-Nano-95B-A7B-Preview-UD-Q4_K_XL-00001-of-00002.gguf";
        host = "0.0.0.0";
        port = "\${PORT}";

        # Server
        # Above two decoding requests gufo skips MTP and batches them instead.
        sessions = 4;
        requestTimeoutMs = 0;

        # Model
        servedModelName = "nemochonk-nano";
        inherit context;
        speculative = "mtp";
        mtpModel = "${modelDir}/mtp-NemoChonk-Nano-95B-A7B-Preview-Q8_0.gguf";

        # Sampling
        # hindsight consolidation runs past 8192 (thinking plus JSON) and ends finish=length
        maxTokens = 16384;

        # Cache
        cacheDisk = "/var/cache/llama-swap/gufo-nemochonk";
        cacheDiskBytes = 4294967296;
        cacheDiskStagingBytes = 536870912;

        # Image input
        extraArgs = [
          "--mmproj" "${modelDir}/mmproj-BF16.gguf"
          # main model on kronos: its prompt cache may use all free RAM but 5 GiB, and gives it
          # back when another model (qwen4 Q4, fixed 16 GiB cache) needs it
          "--cache-ram-reserve-bytes" "5368709120"
        ];
      };
    in
    {
      services.gufo-model-sync.models = [ "nemochonk-nano-95b-a7b-q4" ];
      services.llama-swap.settings.models."nemochonk-nano" = {
        env = [ "GPU_MAX_HW_QUEUES=1" ];
        cmd = "${gufoNemochonk}";
        checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
        capacities.mem = 70; # GiB of unified memory for the llama-swap capacity router: 57 GB of weights plus KV cache; policy, not measured
        evict_cost = 30;
        ttl = 3600; # Unload after 1 hour idle.
        # first byte waits for the whole prefill: a cold 400k-token prompt can run past 10 min
        timeouts.responseHeader = 1800;
        aliases = [ ];
      };
    };
}
