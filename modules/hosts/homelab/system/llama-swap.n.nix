{
  flake.modules.nixos.homelab = {
    # llama-swap model budget: 125 GiB total, minus ~17 GiB for the OS and
    # homelab services (nextcloud, immich, postgres, ...).
    fi.llama-swap.memoryBudgetGiB = 108;

    # Download only: no llama-swap entry serves it yet.
    services.gufo-model-sync.models = [ "deepseek41-q2" ];

    # forge's llama-swap, reachable as `forge/<model>`; unqualified names stay local.
    services.llama-swap.settings.peers.forge = {
      proxy = "http://forge.ts.fedeizzo.dev:11435"; # MagicDNS, over the tailnet
      models = [
        "qwen3.8-27b"
        "qwen-flash"
        "lfm3-1.7b"
        "lfm3-vl"
        "lfm3-audio-asr"
        "lfm3-audio-tts"
        "lfm3-1.7b-gpu"
        "lfm3-vl-gpu"
        "lfm3-audio-asr-gpu"
        "lfm3-audio-tts-gpu"
        "d1"
        "inkling-2-mini"
        "qwen4-35b-a3b"
        "qwen4-35b-a3b-q8"
        "ds4.1"
      ];
      timeouts.responseHeader = 600; # cold start of a 27B model
    };

    # kronos runs the same llama-swap modules as forge (shared + ds4.1), so the same models,
    # reachable as `kronos/<model>`.
    services.llama-swap.settings.peers.kronos = {
      proxy = "http://kronos.ts.fedeizzo.dev:11435"; # MagicDNS, over the tailnet
      models = [
        "qwen3.8-27b"
        "qwen-flash"
        "lfm3-1.7b"
        "lfm3-vl"
        "lfm3-audio-asr"
        "lfm3-audio-tts"
        "lfm3-1.7b-gpu"
        "lfm3-vl-gpu"
        "lfm3-audio-asr-gpu"
        "lfm3-audio-tts-gpu"
        "d1"
        "inkling-2-mini"
        "qwen4-35b-a3b"
        "qwen4-35b-a3b-q8"
        "ds4.1"
        # retrieval, for hindsight (all of its models run on kronos)
        "embeddinggemma-2"
        "qwen3-reranker-0.6b"
      ];
      timeouts.responseHeader = 600; # cold start of a 27B model
    };
  };
}
