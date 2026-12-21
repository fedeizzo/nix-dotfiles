{
  # Hindsight memory server (https://hindsight.vectorize.io): native API plus the control plane
  # UI as a container on memory.fedeizzo.dev. Long-term memory for Hermes, through its
  # hindsight plugin in local_external mode. API on loopback only, no auth: nothing outside
  # this host talks to it.
  flake.modules.nixos.hindsight = { config, lib, pkgs, pkgs-unstable, ... }:
    let
      # from unstable: the release nixpkgs (homelab's pkgs) still ships 1.2.1, and this
      # config (env vars, decision model, query/passage embeddings) targets 1.3.0
      hindsight = pkgs-unstable.hindsight-api-slim;
      port = 8888;
      uiPort = 9999;
      cpVersion = "1.3.0";
      cpDigest = "sha256:df58ce2597e837f359684cfe0e004aaa93bbb89983f1f1b8bd2cab881b457554";
      # homelab llama-swap through traefik (internal, no auth)
      llamaSwap = "https://llama.fedeizzo.dev/v1";
      pg = config.services.postgresql;
    in
    {
      systemd.services.hindsight = {
        description = "Hindsight memory API";
        wantedBy = [ "multi-user.target" ];
        # postgresql-setup creates the role and database; postgresql's ExecStartPost sets the
        # password and adds the vector extension
        requires = [ "postgresql.target" ];
        after = [ "postgresql.target" "network-online.target" ];
        wants = [ "network-online.target" "llama-swap.service" ];

        environment = {
          HINDSIGHT_API_HOST = "127.0.0.1";
          HINDSIGHT_API_PORT = toString port;
          # TCP, not the socket: pg_hba has no local peer line for hindsight, only
          # "host hindsight hindsight samehost md5". The password comes from PGPASSWORD (read by
          # both asyncpg and psycopg2), so it never needs URL-encoding into the DSN.
          HINDSIGHT_API_DATABASE_URL = "postgresql://hindsight@127.0.0.1:${toString pg.settings.port}/hindsight";

          # one model for retain, consolidation and reflect (no per-operation overrides):
          # fast MoE for per-turn retain, 1M window for consolidation prompts, which reach
          # 100K-200K tokens once a backlog builds (pending facts + observations + sources)
          HINDSIGHT_API_LLM_PROVIDER = "openai";
          HINDSIGHT_API_LLM_BASE_URL = llamaSwap;
          HINDSIGHT_API_LLM_MODEL = "kronos/qwen4-35b-a3b";
          # llama-swap needs no key, but the openai provider wants one set (the embeddings
          # provider falls back to it)
          HINDSIGHT_API_LLM_API_KEY = "none";
          # per-request deadline (default 120s): long consolidation calls ran past it and
          # hindsight hung up mid-generation (llama-swap logged 499). Matches llama-swap's 600s
          # responseHeader timeout.
          HINDSIGHT_API_LLM_TIMEOUT = "600";
          # reflect falls back to the global deadline once it is set; keep it short for live queries
          HINDSIGHT_API_REFLECT_LLM_TIMEOUT = "120";
          # grammar-enforced json_schema (gufo supports it): no unparseable replies, so no
          # retry loop resending the same huge consolidation prompt up to 12 times
          HINDSIGHT_API_LLM_STRICT_SCHEMA = "true";
          # qwen4 thinks by default. On consolidation (8 facts, ~60 observations) open-ended
          # thinking spent the whole 8192-token output looping on classifications and returned
          # empty content (finish_reason length). Low effort keeps some reasoning on every
          # hindsight call (gufo honors reasoning_effort: ~0.6x default reasoning tokens) and
          # smaller consolidation batches below cut the work per call.
          HINDSIGHT_API_LLM_REASONING_EFFORT = "low";
          # Qwen's sampling for qwen4-35b-a3b (generation_config.json: temperature 1.0, top_p
          # 0.95, top_k 20) on every phase. Hindsight's own defaults (consolidation 0.0, retain
          # 0.1, reflect 0.9) assume a model without a reasoning phase: greedy decoding is what
          # makes a thinking model loop. The global temperature overrides all of them (no
          # per-operation one is set); its fail-fast + bisection does not rely on it.
          HINDSIGHT_API_LLM_TEMPERATURE = "1.0";
          # cache_capture = false (gufo): hindsight prompts are one-off extraction and
          # consolidation calls that rarely share a prefix. They still reuse matching
          # checkpoints but store none, so they stop evicting Hermes' long conversations
          # from the 16 GiB RAM prompt cache. llama-swap forwards the field unchanged.
          HINDSIGHT_API_LLM_EXTRA_BODY = builtins.toJSON { top_p = 0.95; top_k = 20; cache_capture = false; };
          # facts per consolidation call (default 8): halves the classifications per reply
          HINDSIGHT_API_CONSOLIDATION_LLM_BATCH_SIZE = "4";
          # titan serves Hermes on the same model: leave most of its sessions to live chat
          HINDSIGHT_API_LLM_MAX_CONCURRENT = "2";

          # bound consolidation prompts instead of leaning on the window. Source facts are
          # set explicitly: the default differs between versions (-1 is unlimited)
          HINDSIGHT_API_CONSOLIDATION_SOURCE_FACTS_MAX_TOKENS = "4096";
          HINDSIGHT_API_CONSOLIDATION_RECALL_BUDGET = "low";
          # queue depth and consolidation backlog gauges for prometheus (periodic COUNT queries)
          HINDSIGHT_API_METRICS_BACKLOG_ENABLED = "true";

          # conversations mix English and Italian: store every fact in English so recall
          # matches across languages, and keyword search without language stemming
          HINDSIGHT_API_LLM_OUTPUT_LANGUAGE = "English";
          HINDSIGHT_API_TEXT_SEARCH_EXTENSION_NATIVE_LANGUAGE = "simple";

          # short durable facts (default mode, set explicitly): verbose costs tokens on every
          # retain and swells consolidation. The mission steers what is kept without
          # replacing the built-in rules (dates, coreference, output format), unlike custom.
          # Documents can get their own strategy (chunks/verbatim) per bank later.
          HINDSIGHT_API_RETAIN_EXTRACTION_MODE = "concise";
          HINDSIGHT_API_RETAIN_MISSION = lib.concatStringsSep " " [
            "Personal assistant memory for one user, Federico."
            "Keep durable facts that will still matter in a month: his preferences and habits,"
            "health and wellbeing, personal life, decisions and their reasons, ongoing projects"
            "and their state, plans and commitments with dates, people he mentions and their"
            "relation to him, and how his homelab and devices are set up."
            "Skip transient chatter, greetings, the assistant's own reasoning, step-by-step"
            "command output, raw tool or MCP results (summarise only what was learned from them),"
            "and anything already obvious from the current conversation."
            "Never store secrets: passwords, API keys, tokens, private keys, recovery codes."
          ];

          # slim build has no local models: embeddings and reranker are gufo models on kronos, through
          # the homelab llama-swap peer (it strips the kronos/ prefix, so gufo's model-name check passes).
          # The vector dimension is read from the model on first start; changing model later
          # means wiping the bank (see the dimension warning in the configuration docs).
          HINDSIGHT_API_EMBEDDINGS_PROVIDER = "openai";
          HINDSIGHT_API_EMBEDDINGS_OPENAI_BASE_URL = llamaSwap;
          HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL = "kronos/embeddinggemma-2";
          # EmbeddingGemma was trained with task prefixes and gufo adds none by default: name
          # them per request (gufo's prompt_name), searches as queries, stored text (facts,
          # observations, pages) as documents. Changing them later changes every vector.
          HINDSIGHT_API_QUERY_EMBEDDINGS_OPENAI_EXTRA_BODY = builtins.toJSON { prompt_name = "query"; };
          HINDSIGHT_API_PASSAGE_EMBEDDINGS_OPENAI_EXTRA_BODY = builtins.toJSON { prompt_name = "document"; };
          # cohere provider with a base URL posts straight to it: give the full /rerank path
          HINDSIGHT_API_RERANKER_PROVIDER = "cohere";
          HINDSIGHT_API_RERANKER_COHERE_BASE_URL = "${llamaSwap}/rerank";
          HINDSIGHT_API_RERANKER_COHERE_MODEL = "kronos/qwen3-reranker-0.6b";
          HINDSIGHT_API_RERANKER_COHERE_API_KEY = "none";

          # decision model: d1 (llama-swap, gufo serve decision) answers the yes/no, pick-one
          # and score calls of consolidation, reflect and page refresh, so fewer of them reach
          # the LLM; the LLM still writes every text. `typesafe` speaks System One
          # (<base>/v1/systemone, model in the body) and is one of the two providers reflect
          # and pages accept. A failed call falls back to the LLM path.
          HINDSIGHT_API_DECISION_MODEL_PROVIDER = "typesafe";
          HINDSIGHT_API_DECISION_MODEL_BASE_URL = lib.removeSuffix "/v1" llamaSwap;
          HINDSIGHT_API_DECISION_MODEL_MODEL = "kronos/d1";
          HINDSIGHT_API_DECISION_MODEL_API_KEY = "none"; # required when a provider is set
          # d1 runs with a 16384 context (llama-swap d1.nix, the extension's bound). Requests
          # are counted in typesafe's default vocabulary (jev), not d1's LFM one: keep a margin
          HINDSIGHT_API_DECISION_MODEL_MAX_REQUEST_TOKENS = "12000";
          # recall keeps the reranker: there the decision model would be the ranker, with no
          # fallback, and d1 unloads when idle
          HINDSIGHT_API_RECALL_DECISION_MODEL_PROVIDER = "none";

          # every request needs `Authorization: Bearer <key>` (except /health, /metrics): the
          # loopback API is reachable by any local process, hermes' LLM-driven shell tools
          # included. Key exported by the script below; hermes and the control plane get it
          # through sops templates.
          HINDSIGHT_API_TENANT_EXTENSION = "hindsight_api.extensions.builtin.tenant:ApiKeyTenantExtension";

          # litellm, tokenizers and friends write caches under HOME
          HOME = "/var/cache/hindsight";
        };

        script = ''
          PGPASSWORD="$(tr -d '\n' < "$CREDENTIALS_DIRECTORY/pg-password")"
          HINDSIGHT_API_TENANT_API_KEY="$(tr -d '\n' < "$CREDENTIALS_DIRECTORY/api-key")"
          export PGPASSWORD HINDSIGHT_API_TENANT_API_KEY
          exec ${lib.getExe hindsight}
        '';

        serviceConfig = {
          DynamicUser = true;
          # root-owned 0400 secrets: systemd reads them as root and hands copies over
          LoadCredential = [
            "pg-password:${config.sops.secrets.hindsight-pg-password.path}"
            "api-key:${config.sops.secrets.hindsight-api-key.path}"
          ];
          # all state lives in postgres; this is cache only, so no /persist entry
          CacheDirectory = "hindsight";
          Restart = "on-failure";
          RestartSec = 5;

          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateDevices = true;
          ProtectProc = "invisible";
          ProtectClock = true;
          ProtectHostname = true;
          ProtectKernelLogs = true;
          ProtectKernelModules = true;
          ProtectKernelTunables = true;
          ProtectControlGroups = true;
          CapabilityBoundingSet = "";
          RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" ];
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          SystemCallArchitectures = "native";
          SystemCallFilter = [ "@system-service" "~@privileged @resources" ];
          SystemCallErrorNumber = "EPERM";
          PrivateUsers = true;
          PrivateIPC = true;
          RemoveIPC = true;
          DevicePolicy = "closed";
          UMask = "0077";
          # no MemoryDenyWriteExecute: python native extensions (numpy, uvloop, cffi) may need W+X
        };
      };

      # control plane (web UI): not in nixpkgs, upstream's image, pinned by digest. Its version
      # must match the API's (unstable hindsight-api-slim): the assertion below fails the build
      # when nixpkgs bumps the API, so bump cpVersion and cpDigest with it.
      virtualisation.oci-containers.containers.hindsight-control-plane = {
        image = "ghcr.io/vectorize-io/hindsight-control-plane:${cpVersion}@${cpDigest}";
        autoStart = true;
        environment = {
          # the image's start-all.sh ignores HOSTNAME/PORT (default 0.0.0.0:9999, which on the
          # host network would be reachable from the LAN without traefik): it reads these
          HINDSIGHT_CP_HOSTNAME = "127.0.0.1";
          HINDSIGHT_CP_PORT = toString uiPort;
          HINDSIGHT_CP_DATAPLANE_API_URL = "http://127.0.0.1:${toString port}";
          # never read by the control plane: start-all.sh skips its embedded-pg0 writability
          # check (it touches /home/node/.pg0, which fails on the read-only root) when set
          HINDSIGHT_API_DATABASE_URL = "external";
        };
        # HINDSIGHT_CP_DATAPLANE_API_KEY
        environmentFiles = [ config.sops.templates."hindsight-control-plane.env".path ];
        # host network: the API is loopback only. The rest is locked down: `node` (uid 1000 in
        # node:24-alpine) instead of the image's root, read-only root, no capabilities. Next.js
        # writes only its image cache.
        extraOptions = [
          "--network=host"
          "--user=1000:1000"
          "--read-only"
          "--tmpfs=/tmp:rw,noexec,nosuid,size=64m"
          "--tmpfs=/app/control-plane/.next/cache:rw,noexec,nosuid,size=256m,uid=1000,gid=1000"
          "--cap-drop=ALL"
          "--security-opt=no-new-privileges"
        ];
      };

      assertions = [{
        assertion = hindsight.version == cpVersion;
        message = "hindsight: control plane ${cpVersion} != API ${hindsight.version}; bump cpVersion and cpDigest";
      }];
      # docker-/podman- prefix follows the oci-containers backend (docker on homelab)
      systemd.services."${config.virtualisation.oci-containers.backend}-hindsight-control-plane" = {
        wants = [ "hindsight.service" ];
        after = [ "hindsight.service" ];
      };

      fi.services = [
        {
          name = "hindsight";
          subdomain = "memory";
          port = uiPort;
          # tailnet only, behind authentik forward-auth: the control plane has no login of its
          # own and can read and delete every memory
          isExposed = false;
          authType = "proxy";
          dashboardSection = "Tools";
          # state lives in postgres (backed up by postgresqlBackup); the UI keeps none
          toPersist = [ ];
          toBackup = [ ];
        }
      ];

      # /metrics is always on; backlog gauges (hindsight_async_operations,
      # hindsight_consolidation_backlog) are opt-in via HINDSIGHT_API_METRICS_BACKLOG_ENABLED
      services.prometheus.scrapeConfigs = lib.mkIf config.services.prometheus.enable [
        {
          job_name = "hindsight";
          static_configs = [{ targets = [ "127.0.0.1:${toString port}" ]; }];
        }
      ];

      # the secret itself is declared by the postgres module (hindsight-pg-password); restart
      # hindsight too when it changes
      sops.secrets.hindsight-pg-password.restartUnits = [ "hindsight.service" ];

      # shared bearer key: hindsight checks it, hermes and the control plane send it
      sops.secrets.hindsight-api-key = {
        sopsFile = ./hindsight-homelab-secrets.yaml;
        format = "yaml";
        mode = "0400"; # root: read through LoadCredential and the templates below
        restartUnits = [ "hindsight.service" "${config.virtualisation.oci-containers.backend}-hindsight-control-plane.service" "hermes-agent.service" ];
      };
      sops.templates."hindsight-control-plane.env".content = ''
        HINDSIGHT_CP_DATAPLANE_API_KEY=${config.sops.placeholder.hindsight-api-key}
      '';
      # read by the hermes module (environmentFiles, copied into $HERMES_HOME/.env at activation)
      sops.templates."hermes-hindsight.env".content = ''
        HINDSIGHT_API_KEY=${config.sops.placeholder.hindsight-api-key}
      '';
    };
}
