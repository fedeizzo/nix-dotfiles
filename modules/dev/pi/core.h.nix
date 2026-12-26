{ lib, config, ... }:

let
  # Local models come from the llama-swap catalog (modules/services/ai-workflows/llama-swap/catalog.nix).
  # homelab serves its own models unprefixed and proxies the other hosts as `<host>/<model>`.
  mkId = name: host: if host == "homelab" then name else "${host}/${name}";

  mkLocalModel = name: model: host: {
    id = mkId name host;
    input = [ "text" ] ++ lib.optional model.images "image";
    reasoning = true;
    contextWindow = model.context;
    inherit (model) maxTokens;

    thinkingLevelMap = {
      off = null; # omit / set null so omitWhenOff takes effect cleanly
      minimal = "low";
      low = "low";
      medium = "medium";
      high = "high";
      xhigh = "xhigh";
      max = "max";
    } // model.efforts;

    compat = {
      thinkingFormat = "chat-template";
      chatTemplateKwargs = {
        enable_thinking = { "$var" = "thinking.enabled"; };
        reasoning_effort = { "$var" = "thinking.effort"; omitWhenOff = true; };
      };
    };
  };

  # Decision models answer typed questions (pi's `classify`), they cannot chat. They set `api`
  # themselves: the provider's applies to chat models only.
  mkDecisionModel = name: model: host: {
    type = "classifier";
    id = mkId name host;
    api = "typesafe-system-one"; # <baseUrl>/systemone
    contextWindow = model.context;
  };

  mkModels = mk: models: lib.concatLists
    (lib.mapAttrsToList (name: model: map (mk name model) model.hosts) models);

  localModels = mkModels mkLocalModel config.chatModels
    ++ mkModels mkDecisionModel config.decisionModels;
in
{
  flake-file.inputs.llm-agents.url = "github:numtide/llm-agents.nix";

  flake.modules.homeManager.pi-core = { pkgs, inputs, ... }: {
    programs.pi-coding-agent = {
      enable = true;
      package = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.pi;
      # Heavy tools (codegraph, semble) live in the pi-heavy module.
      extraPackages = with pkgs; [
        gnugrep
        findutils
        git
        fd
        ripgrep
        nodejs
        python3
        jujutsu
        nix
        direnv
        go
        golangci-lint
        gcc
        curl
        gnused
        gnumake
      ];
      settings = {
        lastChangelogVersion = "0.81.1";
        defaultProvider = "llamaswap";
        defaultModel = "kronos/nemochonk-nano";
        defaultThinkingLevel = "medium";
        hideThinkingBlock = false;
        quietStartup = false;
        treeFilterMode = "all";
        enableInstallTelemetry = false;
        packages = [
          # --- Context & Token Optimization ---
          # Dynamic compaction, sandboxing, and history pruning to keep KV cache lean
          "npm:context-mode"
          "npm:pi-context"

          # --- Interaction & Workflow Extensions ---
          # Structured agent interactions, side chats, argument expansion, and web access
          "npm:@juicesharp/rpiv-ask-user-question"
          "npm:@juicesharp/rpiv-btw"
          "npm:@juicesharp/rpiv-todo"
          "npm:@juicesharp/rpiv-web-tools"
          "npm:@juicesharp/rpiv-args"
          "npm:@juicesharp/rpiv-i18n"

          # --- Model Control & Prompt Steering ---
          # Thinking effort toggling and behavioral/style constraints
          "npm:pi-effort"
          "git:github.com/jonjonrankin/pi-caveman"

          # --- Synchronous Subagent Orchestration ---
          # Blocking subagents with fork-context inheritance (parent context + cache-warm)
          # Config: ~/.pi/agent/extensions/subagent/config.json (asyncByDefault:true, defaultSubagentContext:fork)
          # Model/thinking routing: subagents.* keys below in settings
          "npm:pi-subagents"

          # --- Safety & Guardrails ---
          # Filesystem boundary enforcement

          # --- Environment & Shell Integration ---
          # Automatic per-directory environment variables
          "npm:pi-direnv"

          # --- UI & Statusline ---
          # Terminal enhancements and footer statistics
          "npm:pi-powerline-footer"
        ];
        compaction = {
          enabled = true;
          reserveTokens = 8192;
          keepRecentTokens = 28000;
        };
        # Subagent model/thinking routing (pi-subagents reads these from Pi settings).
        # Precedence: per-run override > agent frontmatter > agentOverrides > defaultModel > parent model.
        # Orchestrator and subagents both use kronos/nemochonk-nano: forked context needs the same window.
        # Lean-orchestrator contract: orchestrator passes output:"<agent>.md" + outputMode:"file-only"
        # on every subagent call, so reports land under ~/.pi/subagent-outputs/ and only a compact
        # file reference returns to the orchestrator. Agents below with a frontmatter `output` path
        # are forced file-only as a safety net; the others rely on the per-call output arg.
        subagents = {
          defaultModel = "kronos/nemochonk-nano";
          defaultThinking = "xhigh";
          agentOverrides = {
            oracle = {
              model = "kronos/nemochonk-nano";
              thinking = "xhigh";
            };
            # Report agents ship a frontmatter `output` path; force file-only so the
            # orchestrator receives only a compact reference instead of full output.
            scout = {
              outputMode = "file-only";
            };
            researcher = {
              outputMode = "file-only";
            };
          };
        };
        powerline = "default";
        theme = "dark";
      };
      models = {
        providers = {
          llamaswap = {
            baseUrl = "https://llama.fedeizzo.dev/v1";
            api = "openai-completions";
            apiKey = "placeholder";
            compat = {
              supportsDeveloperRole = false;
              supportsReasoningEffort = false;
            };
            models = localModels;
          };
        };
      };
    };

    home.file = {
      ".pi/agent/skills".source = ./config/agent/skills;
      ".pi/agent/extensions".source = ./config/agent/extensions;
    };
  };

}
