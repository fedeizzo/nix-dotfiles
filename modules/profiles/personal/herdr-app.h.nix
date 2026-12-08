{
  # Session graph: a live map of agent sessions across every herdr-core machine
  # (see herdr-app/mods/sessiongraph/README.md). Personal tooling for this laptop.
  flake.modules.homeManager.profile-personal = { lib, options, ... }: {
    # profile-personal is also used on servers without herdr-app (forge, kronos):
    # contribute only when its options exist.
    config = lib.optionalAttrs (options ? fi.herdrApp) {
      fi.herdrApp = {
        extraMods.sessiongraph = ./herdr-app/mods/sessiongraph;
        # One of the side panels beside Files, Changes and Issues: tabs-jj shows a
        # Sessions button for it once it is in panel-body.
        extraLayoutPatches = [
          {
            layouts = [ "main-jj" ];
            id = "panel-body";
            append = [
              {
                id = "sessiongraph";
                type = "block";
                content.mod = "sessiongraph";
              }
            ];
          }
        ];
        # Same form as the gh-issues key (ctrl-shift-g).
        extraKeys.global."ctrl-shift-m" = ''layout.select:{"stack":"panel-body","child":"sessiongraph"}'';
      };
    };
  };
}
