# Remote builds: oven hands its heavy derivations to forge over the tailnet.
# forge fetches inputs from the binary caches itself (builders-use-substitutes), so only the
# finished outputs travel back to the laptop. When forge is unreachable, oven builds locally.
let
  builderUser = "nixremote";

  # Public half of remote-builds-oven-secrets.key, the key oven's nix-daemon (root) signs in with.
  ovenBuilderPubKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE13Ms1sVAcGn0qZF8Twi5QGhLMkTAsTpfMEvTTdn61c root@oven-nix-builder";

  # forge's SSH host key, pinned so the daemon never stops at a host-key prompt.
  forgeHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIO+5Aw9gYrmC41XuIWvXnsEd+WdDeX/GNMJs6p7li3BA";
in
{
  # Builder side: an unprivileged login that only runs builds. It is in trusted-users
  # (modules/system/nix/nix.n.nix), which lets it ship unsigned store paths.
  flake.modules.nixos.remote-builder = {
    users.groups.${builderUser} = { };
    users.users.${builderUser} = {
      isSystemUser = true;
      group = builderUser;
      # nix-daemon --stdio needs a real shell for the SSH command.
      useDefaultShell = true;
      openssh.authorizedKeys.keys = [ ovenBuilderPubKey ];
    };
  };

  # Client side: oven sends builds to forge.
  flake.modules.nixos.remote-builds = { config, ... }:
    let
      forgeAddress = config.fi.fleet.forge.ipv4;
    in
    {
      sops.secrets.remote-builds-ssh-key = {
        sopsFile = ./remote-builds-oven-secrets.key;
        format = "binary";
        mode = "0400";
      };

      programs.ssh.knownHosts.forge = {
        hostNames = [ forgeAddress "forge.ts.fedeizzo.dev" ];
        publicKey = forgeHostKey;
      };

      nix = {
        distributedBuilds = true;
        settings.builders-use-substitutes = true;
        buildMachines = [{
          hostName = forgeAddress;
          sshUser = builderUser;
          sshKey = config.sops.secrets.remote-builds-ssh-key.path;
          protocol = "ssh-ng";
          systems = [ "x86_64-linux" ];
          maxJobs = 16;
          speedFactor = 4;
          supportedFeatures = [ "nixos-test" "benchmark" "big-parallel" "kvm" ];
        }];
      };
    };
}
