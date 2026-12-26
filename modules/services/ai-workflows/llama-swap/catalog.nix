# Constants aspect: the chat and decision models llama-swap serves, for clients that need more than a name
# (pi builds its model list from it, modules/dev/pi/core.h.nix). Each entry is declared in the
# model's own file under ./models/, next to its llama-swap module.
{ lib, config, ... }:

let
  inherit (lib) mkOption types;

  hosts = mkOption {
    type = types.listOf (types.enum (lib.attrNames config.fleet.servers));
    description = ''
      Hosts that serve the model through homelab's llama-swap. For forge and kronos the
      model must also be in the peer list in modules/hosts/homelab/system/llama-swap.n.nix.
    '';
  };

  decisionModel = types.submodule {
    options = {
      inherit hosts;
      context = mkOption {
        type = types.ints.positive;
        description = "Context window in tokens, the same value gufo is started with.";
      };
    };
  };

  chatModel = types.submodule {
    options = {
      inherit hosts;
      context = mkOption {
        type = types.ints.positive;
        description = "Context window in tokens, the same value gufo is started with.";
      };
      maxTokens = mkOption {
        type = types.ints.positive;
        default = 16384; # enough runway to finish thinking
        description = "Output tokens a client should ask for, thinking included.";
      };
      images = mkOption {
        type = types.bool;
        default = false;
        description = "Whether the model accepts image input.";
      };
      efforts = mkOption {
        type = types.attrsOf types.str;
        default = { };
        example = { high = "xhigh"; };
        description = ''
          Client thinking levels to send as a different reasoning_effort. Other levels are
          sent as they are: gufo maps them to what the model supports.
        '';
      };
    };
  };
in
{
  options.chatModels = mkOption {
    type = types.attrsOf chatModel;
    default = { };
    description = "Chat models served by llama-swap, by model name.";
  };

  options.decisionModels = mkOption {
    type = types.attrsOf decisionModel;
    default = { };
    description = "Decision models served by llama-swap on /v1/systemone, by model name.";
  };
}
