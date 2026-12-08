# Qwen4-35B-A3B (MoE, text + images) with DFlash-2 speculative decoding, served
# by gufo, in two sizes: Q4 (UD-Q4_K_XL) and Q8 (UD-Q8_K_XL, ~half Q4's speed).
# Weights: gufo models `qwen4-35b-a3b-q4` and `qwen4-35b-a3b-q8`, synced by
# gufo-model-sync; each ships its own DFlash2 drafter and image projector.
{
  flake.modules.nixos.llama-swap-qwen4 = { inputs, pkgs, config, lib, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;

      mkQwen4 = { gufoModel, quant, name }:
        let
          dir = "${modelsDir}/${gufoModel}";
        in
        inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe {
          modality = "llm";

          # First shard; gufo finds the other.
          model = "${dir}/UD-${quant}/Qwen4-35B-A3B-UD-${quant}-00001-of-00002.gguf";
          dflashModel = "${dir}/Qwen4-35B-A3B-DFlash2-Q4_K_M.gguf";
          host = "0.0.0.0";
          port = "\${PORT}";

          # Model
          servedModelName = name;
          context = 262144;

          # Speculative Decoding (DFlash-2)
          speculative = "dflash2";

          # Scheduling
          maxPending = 16;
          maxPendingPerClient = 4;
          requestTimeoutMs = 0;

          maxTokens = 8192;

          # Image input
          extraArgs = [
            "--mmproj" "${dir}/mmproj-BF16.gguf"
            "--cache-ram-reserve-bytes" "5368709120" # prompt cache may use all free RAM but 5 GiB
          ];
        };

      variants = {
        "qwen4-35b-a3b" = { gufoModel = "qwen4-35b-a3b-q4"; quant = "Q4_K_XL"; };
        "qwen4-35b-a3b-q8" = { gufoModel = "qwen4-35b-a3b-q8"; quant = "Q8_K_XL"; };
      };
    in
    {
      services.gufo-model-sync.models = lib.mapAttrsToList (_: v: v.gufoModel) variants;
      services.llama-swap.settings.models = lib.mapAttrs
        (name: v: {
          env = [ "GPU_MAX_HW_QUEUES=1" ];
          cmd = "${mkQwen4 (v // { inherit name; })}";
          checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
          ttl = 600; # Unload after 10 minutes idle.
          timeouts.responseHeader = 600;
          aliases = [ ];
        })
        variants;
    };
}
