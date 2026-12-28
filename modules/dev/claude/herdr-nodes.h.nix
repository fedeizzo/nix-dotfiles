# The herdr-nodes skill, with the table of models on each node built from every host's
# services.gufo-model-sync.models. homelab only (modules/system/user/mixer.n.nix): its hc is the
# only one that knows the other nodes.
{
  flake.modules.homeManager.herdr-nodes = { inputs, lib, ... }:
    let
      nodes = [
        { host = "homelab"; name = "homelab"; }
        { host = "forge"; name = "anvil"; }
        { host = "kronos"; name = "titan"; }
      ];
      modelsOf = host: inputs.self.nixosConfigurations.${host}.config.services.gufo-model-sync.models;
      columns = map (node: node // { models = modelsOf node.host; }) nodes;

      row = cells: "| ${lib.concatStringsSep " | " cells} |";
      table = lib.concatStringsSep "\n" (
        [
          (row ([ "model" ] ++ map (c: c.name) columns))
          (row (map (_: "---") ([ null ] ++ columns)))
        ]
        ++ map
          (model: row ([ "`${model}`" ] ++ map (c: if lib.elem model c.models then "yes" else "-") columns))
          (lib.naturalSort (lib.unique (lib.concatMap (c: c.models) columns)))
      );
    in
    {
      programs.claude-code.skills.herdr-nodes =
        builtins.replaceStrings [ "@gufoModels@" ] [ table ]
          (builtins.readFile ./config/skills/herdr-nodes/SKILL.md);
    };
}
