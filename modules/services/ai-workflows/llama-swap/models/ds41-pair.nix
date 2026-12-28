# DeepSeek-V4.1-Flash (UD-Q2_K_XL) split over homelab and forge (gufo TP=2, one half of every
# weight each) through the USB4 RDMA link. https://gufo.blog/docs/development/two-machines
#
# Clients call `ds4.1-pair` on homelab. The two llama-swaps start and stop the ranks together:
# - homelab's `cmd` is rank 1, which has no HTTP server. Its `proxy` is forge's llama-swap, so the
#   health check on /upstream/ds4.1-pair/ready makes forge load rank 0, and waits for it.
# - forge's `cmd` is rank 0, which serves HTTP. When either rank exits, the other one exits too.
# homelab may dial forge but not the reverse (headscale.n.nix), so forge can't start the pair.
#
# The ranks refuse to pair when their options, model files or gufo builds differ: deploy both hosts.
let
  name = "ds4.1-pair";
  context = 524288;
in
{
  chatModels.${name} = {
    inherit context;
    hosts = [ "homelab" ];
    images = true;
    efforts = { xhigh = "high"; max = "high"; };
  };

  flake.modules.nixos.llama-swap-ds41-pair = { inputs, pkgs, lib, config, hostname, ... }:
    let
      isRank0 = hostname == "forge";
      pairAddress = "${config.fi.fleet.forge.ipv4}:29630"; # and the next two ports (usb4-rdma.n.nix)
      tokenFile = "/tmp/gufo-pair.token"; # the unit has PrivateTmp

      modelDir = "${config.services.gufo-model-sync.directory}/deepseek41-q2";

      # Everything but the rank options must be the same on both hosts.
      serve = inputs.gufo.lib.${pkgs.stdenv.hostPlatform.system}.mkGufoServe ({
        modality = "llm";
        model = "${modelDir}/UD-Q2_K_XL/DeepSeek-V4.1-Flash-1214-UD-Q2_K_XL-00001-of-00007.gguf";
        servedModelName = name;
        inherit context;
        sessions = 4;
        speculative = "dspark";
        dsparkModel = "${modelDir}/DeepSeek-V4.1-Flash-1214-DSpark-draft-Q2K-Q4K.gguf";

        temperature = 0.0; # 0.0 to get DSpark on default requests
        maxTokens = 8192;

        extraArgs = [
          "--mmproj" "${modelDir}/mmproj-BF16.gguf"
          # The prompt cache leaves 5 GiB free. Its size stays automatic: rank 0 sizes it from the
          # host with less room.
          "--cache-ram-reserve-bytes" "5368709120"
          "--tp-world-size" "2"
          "--tp-token-file" tokenFile
          "--tp-gid-index" "1"
          # No --tp-rdma-device: the ranks pick two devices on the same cable.
        ] ++ (if isRank0
          then [ "--tp-rank" "0" "--tp-bind" pairAddress ]
          else [ "--tp-rank" "1" "--tp-peer" pairAddress ]);
      } // lib.optionalAttrs isRank0 {
        host = "0.0.0.0";
        port = "\${PORT}";
      });

      # gufo wants a token file owned by the serving user, mode 0600. A systemd credential isn't.
      withToken = pkgs.writeShellScript "gufo-pair-with-token" ''
        umask 077
        ${pkgs.coreutils}/bin/rm -f ${tokenFile}
        ${pkgs.coreutils}/bin/cat "$CREDENTIALS_DIRECTORY/gufo-pair-token" > ${tokenFile} || exit 1
        exec "$@"
      '';
    in
    {
      services.gufo-model-sync.models = [ "deepseek41-q2" ];

      sops.secrets.gufo-pair-token = {
        sopsFile = ../gufo-pair-servers-secrets.yaml;
        restartUnits = [ "llama-swap.service" ];
      };

      systemd.services.llama-swap.serviceConfig = {
        LoadCredential = [ "gufo-pair-token:${config.sops.secrets.gufo-pair-token.path}" ];
        RestrictAddressFamilies = [ "AF_NETLINK" ]; # libibverbs lists the RDMA devices over netlink
      };

      services.llama-swap.settings.models.${name} = {
        cmd = "${withToken} ${serve}";
        env = [
          # Not the unit's 1: with one queue the pair decodes at 6 tokens/s instead of 50.
          "GPU_MAX_HW_QUEUES=2"
          # libibverbs with the usb4_rdma provider; gufo's own rdma-core lacks it.
          "LD_LIBRARY_PATH=${lib.getLib config.hardware.thunderbolt-ibverbs.userspaceTools.package}/lib"
        ];
        # The pair needs all the memory llama-swap may use on both hosts: it unloads every other model.
        capacities.mem = config.fi.llama-swap.memoryBudgetGiB;
        evict_cost = 50;
        timeouts.responseHeader = 600;
      } // (if isRank0 then {
        checkEndpoint = "/ready";
        ttl = 0; # homelab's ttl stops rank 1, which stops this rank
      } else {
        proxy = "http://forge.ts.fedeizzo.dev:${toString config.services.llama-swap.port}";
        checkEndpoint = "/upstream/${name}/ready";
        ttl = 1800;
      });
    };
}
