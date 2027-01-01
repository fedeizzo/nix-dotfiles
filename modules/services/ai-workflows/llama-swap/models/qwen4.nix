# Qwen4-35B-A3B (MoE, text + images) with DFlash-2 speculative decoding, served
# by gufo, in two sizes: Q4 (UD-Q4_K_XL) and Q8 (UD-Q8_K_XL, ~half Q4's speed).
# Weights: gufo models `qwen4-35b-a3b-q4` and `qwen4-35b-a3b-q8`, synced by
# gufo-model-sync; each ships its own DFlash2 drafter and image projector.
let
  contexts = { q4 = 768000; q8 = 1048576; };

  # NixOS module serving the variants in `names`.
  mkModule = names: { inputs, pkgs, config, lib, ... }:
    let
      modelsDir = config.services.gufo-model-sync.directory;

      mkQwen4 = { gufoModel, quant, name, context, sessions, cacheArgs }:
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
          inherit context;

          # Speculative Decoding (DFlash-2)
          speculative = "dflash2";

          # Scheduling
          inherit sessions; # requests computing at once; each reserves memory for a full context
          maxPending = 16;
          maxPendingPerClient = 4;
          requestTimeoutMs = 0;

          maxTokens = 8192;

          # Image input
          extraArgs = [
            "--mmproj" "${dir}/mmproj-BF16.gguf"
          ] ++ cacheArgs;
        };

      variants = {
        # Q4 shares kronos with nemochonk, and either may load first. gufo lets the 8 sessions
        # share memory, but refuses to start unless their fixed state plus one full context fits.
        # Measured on kronos (gufo 332b2f7) with nemochonk at 4 x 512K loaded first: 8 x 1M is
        # refused (10 GiB short), 8 x 768K loads and shares one full context between sessions.
        # A fixed prompt cache instead of "all free RAM but 5 GiB": the automatic one sized itself
        # to ~126 GiB, which nemochonk may need when it loads second.
        "qwen4-35b-a3b" = {
          gufoModel = "qwen4-35b-a3b-q4"; quant = "Q4_K_XL"; mem = 80;
          context = contexts.q4; sessions = 8;
          cacheArgs = [ "--cache-ram-bytes" "17179869184" ]; # 16 GiB
        };
        "qwen4-35b-a3b-q8" = { gufoModel = "qwen4-35b-a3b-q8"; quant = "Q8_K_XL"; mem = 58; context = contexts.q8; sessions = 8;
          cacheArgs = [ "--cache-ram-reserve-bytes" "5368709120" ]; # prompt cache may use all free RAM but 5 GiB
        }; # measured 49.6 GiB with a 100k-token prompt; 59 GB of weights may page in
      };

      served = lib.getAttrs names variants;
    in
    {
      services.gufo-model-sync.models = lib.mapAttrsToList (_: v: v.gufoModel) served;
      services.llama-swap.settings.models = lib.mapAttrs
        (name: v: {
          env = [ "GPU_MAX_HW_QUEUES=1" ];
          cmd = "${mkQwen4 { inherit (v) gufoModel quant context sessions cacheArgs; inherit name; }}";
          checkEndpoint = "/ready"; # gufo /health answers 200 during loading; /ready gates on model readiness
          capacities.mem = v.mem; # GiB of unified memory for the llama-swap capacity router
          evict_cost = 5; # higher keeps it loaded over cheaper-to-reload models
          ttl = 600; # Unload after 10 minutes idle.
          timeouts.responseHeader = 600;
          aliases = [ ];
        })
        served;
    };
in
{
  chatModels = {
    "qwen4-35b-a3b" = {
      context = contexts.q4;
      hosts = [ "homelab" "kronos" ]; # not in the forge peer list
      images = true;
    };
    "qwen4-35b-a3b-q8" = {
      context = contexts.q8;
      hosts = [ "forge" "kronos" ];
      images = true;
    };
  };

  flake.modules.nixos.llama-swap-qwen4 = mkModule [ "qwen4-35b-a3b" ];
  flake.modules.nixos.llama-swap-qwen4-q8 = mkModule [ "qwen4-35b-a3b-q8" ]; # forge and kronos only
}
