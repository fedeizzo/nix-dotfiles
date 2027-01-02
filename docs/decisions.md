# Decisions

Why the setup looks the way it does, one short entry per choice. Earlier designs, essays and
tutorials were removed from `docs/`; find them in the version control history.

## Dendritic modules with flake-parts

Every file under `modules/` is a flake-parts module loaded by import-tree, and declares its own
inputs (`flake-file.inputs`) and its NixOS, Home Manager or Darwin modules. A feature lives in one
file across platforms, and hosts compose features by name instead of by path. `flake.nix` is
generated from the modules. The design follows
[Dendritic Design with Flake Parts](https://github.com/Doc-Steve/dendritic-design-with-flake-parts);
its [wiki](https://github.com/Doc-Steve/dendritic-design-with-flake-parts/wiki) names the aspect
patterns (simple, multi context, inheritance, conditional, collector, constants, DRY, factory)
that features are built from.

## Ephemeral root with impermanence

The root btrfs subvolume is wiped at every boot ("erase your darlings"); only paths listed through
impermanence survive under `/persist`. State nobody declared disappears, so the configuration stays
the full description of the machine. Services declare what they keep in `fi.services.toPersist`.

## LUKS unlocked by the TPM

Disks are LUKS-encrypted and unlocked by the TPM (PCR 7) so servers reboot unattended; the PiKVM
covers passphrase entry when the TPM refuses. Without Secure Boot, PCR 7 gives little protection
against physical access (see [backlog](backlog.md#boot-hardening)).

## nixos-anywhere and disko for installs

Hosts are installed over SSH from another machine with the disk layout declared in disko, instead of
per-host install scripts. The same configuration describes the partitions, the install and every
later deploy.

## deploy-rs with magic rollback

Servers are deployed from the repository with deploy-rs, built on the target. Magic rollback undoes
a change that cuts off SSH, so a bad network change doesn't need the console.

## comin with our own rollback guard

comin pulls from GitHub, so no CI holds a key to the servers, but it has no rollback. Running it with
the `test` operation leaves the boot default alone until a health check passes, so even a reboot
undoes a bad deploy. Cachix Deploy has a rollback, but puts a hosted service in control of root.

Servers take a commit one at a time, each after the earlier ones are healthy: updating together, a
broken Headscale on homelab would fail everyone's checks, and a fault the checks miss would hit all of
them. The order follows health instead of a delay, because `main` changes several times a day. forge and
homelab may run different gufo versions for the few minutes in between.

## sops-nix for secrets

Secrets are encrypted in the repository next to the module that uses them, with one age key per
scope. The repository stays the single source of the configuration, and secrets never enter the Nix
store in clear. Server hosts share homelab's key so one key opens every server file.

## One `fi.services` entry per service

A service declares itself once; Traefik routers, DNS records, Glance, Gatus, persistence and backups
are derived from that entry, so they can't drift apart.

## Headscale instead of a WireGuard hub

Headscale replaced a single WireGuard interface that was trusted on homelab, where any peer reached
every port. The tailnet gives per-user and per-tag ACLs with default deny, encrypts server-to-server
traffic, and lets a friend reach one service without seeing the rest. Accepted risks: no Tailnet
Lock, and a node that restarts while homelab is down can't fetch its peers until homelab is back.

## Audiences: access decided by the tailnet

Internal services are grouped by who may use them, each group on its own IP. Headscale grants
decide who reaches which IP; Traefik only routes. Access control doesn't depend on Traefik or on
each service getting its own auth right.

## No MagicDNS on the nodes

Servers find each other through `/etc/hosts`, and internal service names are public DNS records
pointing at tailnet-only IPs. No host's DNS depends on tailscaled being up.

## Hosted Tailscale as a rescue path

The PiKVM stays on a separate hosted Tailscale tailnet, so it's reachable when homelab, and with it
Headscale, is down.

## Deluge and Shelfmark in a VPN network namespace

`deluged` runs in its own network namespace, with a WireGuard tunnel to NordVPN as the only way out
(`modules/services/streaming.n.nix`). NordVPN's SOCKS5 proxies refuse UDP, so UDP trackers and DHT
can't work through them. If the tunnel is down, Deluge has no network instead of using the home IP.
Shelfmark and its FlareSolverr instance share the namespace
(`modules/services/apps/books/books.n.nix`) so Cloudflare cookies match the VPN exit IP; Shelfmark
reaches Prowlarr and Deluge's web UI through socket proxies. The rest of homelab doesn't use the
VPN. The server is
pinned: when NordVPN retires it, pick another one with the query in the module.

## DeepSeek split over homelab and forge

`ds4.1-pair` runs one half of the model on each host over USB4, so it stays in memory instead of
streaming from the SSD (`modules/services/ai-workflows/llama-swap/models/ds41-pair.nix`). homelab's
llama-swap starts both halves, because forge may not dial homelab. While it is loaded, neither host
serves another local model. Deploy both hosts together: the halves must run the same gufo.

`ds4.1-pair-uncensored` is the same running model with a LoRA adapter applied per request, not a
second model, so it needs only the adapter's few MB of memory and no reload.

## Documentation as Markdown in the repository

Docs are plain Markdown next to the code, read on GitHub or by agents, instead of a generated
website. Rules: [docs/AGENTS.md](AGENTS.md).
