# Documentation

How this repository is built, installed and operated. Start with the
repository [`README.md`](../README.md); agents start with [`AGENTS.md`](../AGENTS.md).

1. [Install a host](install.md): nixos-anywhere, disko, TPM unlock, and the MacBook.
2. [Operate the hosts](operations.md): switch, deploy, update inputs, roll back.
3. [Secrets](secrets.md): sops files, age keys, adding a secret.
4. [Add a module](adding-a-module.md): apps, services, hosts and `fi.services`.
5. [Network and access](network.md): tailnet, audiences, DNS, Traefik and firewall.
6. [Decisions](decisions.md): why the setup looks the way it does.
7. [Backlog](backlog.md): open ideas and TODOs.

Host notes live next to the hosts:

- [homelab disaster recovery](../modules/hosts/homelab/DISASTER_RECOVERY.md)
- [herdr-app](../modules/apps/herdr-app/README.md)
- [calliope](../modules/services/apps/calliope/README.md)
