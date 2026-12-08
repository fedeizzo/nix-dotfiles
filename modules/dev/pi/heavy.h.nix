{
  flake-file.inputs.llm-agents.url = "github:numtide/llm-agents.nix";

  # Heavy tools exposed to the pi coding agent sandbox (big closures; semble pulls in torch).
  flake.modules.homeManager.pi-heavy = { pkgs, inputs, ... }: {
    programs.pi-coding-agent.extraPackages = with inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}; [
      codegraph
      semble
    ];
  };
}
