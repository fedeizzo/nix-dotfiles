# The servers' user SSH key (the one their logins use for GitHub and to reach other hosts),
# from sops instead of a hand-copied ~/.ssh/id_ed25519. Every server host uses homelab's age key.
let
  sshKey = owner: {
    sopsFile = ./ssh-key-servers-secrets.key;
    format = "binary";
    inherit owner;
    mode = "0400";
    path = "/home/${owner}/.ssh/id_ed25519";
  };

  # Public half of the shared key above. Every server login holds it, so authorizing it lets
  # mixer, anvil and titan reach each other, and pi-roam reach them. Deliberately not authorized for root: no server
  # login can get root on another host.
  serversPubKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILvOfJ4CWTMzkM3aH71bB616u5vxJQ46upPUTgqgOp4U mixer@homelab";
in
{
  flake.modules.nixos.mixer.sops.secrets.ssh-key = sshKey "mixer";
  flake.modules.nixos.forge.sops.secrets.ssh-key = sshKey "anvil";
  flake.modules.nixos.kronos.sops.secrets.ssh-key = sshKey "titan";
  # hermes uses it only through hermes-ssh-agent (hermes.n.nix): root-owned at its default
  # /run/secrets path, loaded into the agent by root, never readable by hermes itself
  flake.modules.nixos.hermes.sops.secrets.hermes-ssh-key = {
    sopsFile = ./ssh-key-servers-secrets.key;
    format = "binary";
    mode = "0400";
    restartUnits = [ "hermes-ssh-agent.service" ];
  };

  # pi-roam's agents use the key directly, like the logins above (pi-roam.n.nix links it)
  flake.modules.nixos.pi-roam.sops.secrets.pi-roam-ssh-key = {
    sopsFile = ./ssh-key-servers-secrets.key;
    format = "binary";
    owner = "pi-roam";
    mode = "0400";
  };

  flake.modules.nixos.mixer.users.users.mixer.openssh.authorizedKeys.keys = [ serversPubKey ];
  flake.modules.nixos.forge.users.users.anvil.openssh.authorizedKeys.keys = [ serversPubKey ];
  flake.modules.nixos.kronos.users.users.titan.openssh.authorizedKeys.keys = [ serversPubKey ];
}
