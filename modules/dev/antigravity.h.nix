{
  flake-file.inputs.llm-agents.url = "github:numtide/llm-agents.nix";

  flake.modules.homeManager.antigravity = { pkgs, lib, inputs, ... }: {
    programs.antigravity-cli = {
      enable = true;
      package = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.antigravity-cli;
    };

    home.packages = [
      pkgs.nodejs-slim
    ];
  };
}
