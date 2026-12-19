{
  flake.modules.nixos.steam = { pkgs, ... }: {
    programs.steam = {
      enable = true;
      extest.enable = true; # Steam Input on Wayland
      protontricks.enable = true;
      extraCompatPackages = [ pkgs.proton-ge-bin ];
    };
    # Per-game Steam launch options (Properties > General > Launch Options):
    #   gamescope -- %command%                 run the game inside gamescope
    #   gamemoderun %command%                  run the game with gamemode
    #   gamescope -- gamemoderun %command%     both
    programs.gamescope = {
      enable = true;
      capSysNice = true;
    };
    programs.gamemode.enable = true;
    hardware.graphics.enable32Bit = true;
  };
}
