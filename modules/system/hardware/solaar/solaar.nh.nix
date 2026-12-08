{
  flake.modules.nixos.solaar = { ... }: {
    programs.solaar = {
      enable = true;
      userService = {
        enable = true;
        window = "hide";
        batteryIcons = "solaar";
      };
    };
  };

  flake.modules.homeManager.solaar = { ... }: {
    xdg.configFile."solaar/config.yaml".source = ./config.yaml;
    xdg.configFile."solaar/rules.yaml".source = ./rules.yaml;
  };
}
