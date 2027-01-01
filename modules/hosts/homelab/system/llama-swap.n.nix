{
  flake.modules.nixos.homelab = { lib, pkgs, config, ... }: {
    # The model store is on the second disk: it would fill most of the root file system.
    services.gufo-model-sync.directory = "/data/gufo/models";

    # /data mounts with nofail. Without the disk both services stay down, so that a sync
    # never downloads the models onto the root file system.
    systemd.services.llama-swap.unitConfig.RequiresMountsFor = [ "/data" ];
    systemd.services.gufo-model-sync = {
      unitConfig.RequiresMountsFor = [ "/data" ];
      serviceConfig.ExecStartPre =
        "+${lib.getExe' pkgs.coreutils "install"} -d -o gufo -g gufo -m 0750 /data/gufo ${config.services.gufo-model-sync.directory}";
    };

    # llama-swap model budget: 125 GiB total, minus ~17 GiB for the OS and
    # homelab services (nextcloud, immich, postgres, ...).
    fi.llama-swap.memoryBudgetGiB = 108;

    # forge's llama-swap, reachable as `forge/<model>`; unqualified names stay local.
    # A chat model added to a peer list also needs the host in its `chatModels` entry (its file in
    # modules/services/ai-workflows/llama-swap/models/), which clients such as pi read.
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
        "clef-2"
        "qwen4-35b-a3b-q8"
        "ds4.1"
        "nemochonk-nano"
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
        "clef-2"
        "qwen4-35b-a3b-q8"
        "ds4.1"
        "nemochonk-nano"
        "qwen4-35b-a3b" # q4, for hindsight
        # retrieval, for hindsight (all of its models run on kronos)
        "embeddinggemma-2"
        "qwen3-reranker-0.6b"
      ];
      timeouts.responseHeader = 600; # cold start of a 27B model
    };
  };
}
