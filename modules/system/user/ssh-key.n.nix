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
in
{
  flake.modules.nixos.mixer.sops.secrets.ssh-key = sshKey "mixer";
  flake.modules.nixos.forge.sops.secrets.ssh-key = sshKey "anvil";
  flake.modules.nixos.kronos.sops.secrets.ssh-key = sshKey "titan";
}
