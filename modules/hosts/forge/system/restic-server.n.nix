{
  # restic REST server: target for homelab's "local" restic job.
  # A plain directory repo only works on the host running restic, so homelab
  # needs a network backend to reach forge (like b2: for Backblaze).
  flake.modules.nixos.forge = { config, ... }:
    let
      port = 47213;
    in
    {
      services.restic.server = {
        enable = true;
        listenAddress = toString port;
        extraFlags = [ "--no-auth" ];
      };

      environment.persistence."/persist".directories = [
        {
          directory = config.services.restic.server.dataDir;
          user = "restic";
          group = "restic";
          mode = "0700";
        }
      ];

      # The server runs with --no-auth: anyone who reaches it can delete or overwrite the backups
      # (encrypted, so unreadable, but not protected from destruction). It's open on the tailnet
      # only, where the Headscale ACL lets just tag:homelab reach it.
      networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ port ];
    };
}
