# Network and access

Who reaches which service, and how. homelab is the single entry point: Traefik serves every
service, Headscale runs the tailnet, and the tailnet decides who reaches the internal services.

![Hosts and the links between them.](../assets/network.svg)

## Hosts

| Host | LAN | Tailnet name | Role |
| --- | --- | --- | --- |
| homelab | `192.168.1.65` (`eth0`) | `homelab.ts.fedeizzo.dev` | Traefik, Headscale, Authentik, every service, DNS (blocky) |
| forge | `eno1` | `forge.ts.fedeizzo.dev` | Compute: llama-swap peer, restic server for homelab's local backup |
| kronos | Wi-Fi `wlp99s0` | `kronos.ts.fedeizzo.dev` | Compute: llama-swap peer |
| oven (laptop), phone | — | — | Clients |

The `<host>.ts.fedeizzo.dev` names map to tailnet IPs in `/etc/hosts`
(generated from `modules/core/fleet.nix`). No node uses tailnet DNS (MagicDNS), so a host's DNS
never depends on tailscaled. Servers use these names to reach each other: llama-swap peers,
collie, restic and harmonia.

## Tailnet

**Headscale** (`modules/services/infra/headscale/headscale.n.nix`) is the tailnet's control server,
at `headscale.fedeizzo.dev`, with login through Authentik OIDC. Relays are Tailscale's public DERP
servers.

- Servers carry `tag:server`; homelab also carries `tag:homelab`. Tags are set on homelab with
  `headscale nodes tag`; a device can't claim one itself.
- Clients join as their owner's user. Linux clients run with `--accept-routes`
  (`modules/system/networking/tailscale.n.nix`); Android accepts routes by default.
- The policy is default deny. Every grant is in `headscale.n.nix`: you reach SSH on the servers and
  DNS on homelab, and the llama-swap UI (`tcp:11435`) on forge and kronos; `tag:homelab` reaches everything on the other servers; servers reach each
  other's harmonia (`tcp:5000`) and SSH, and Loki on homelab (`tcp:3100`).

The hosted Tailscale tailnet is a separate rescue path to the PiKVM. Clients switch to it with
`tailscale switch` only while homelab is down.

> **Warning:** Headscale has no Tailnet Lock. Whoever controls homelab controls who joins the
> tailnet.

## Audiences

An **audience** is the set of people who may reach a non-exposed service: you, plus the tailnet
groups in its `fi.services.groups`. Each audience has a fixed IP on homelab's loopback, from
`10.254.254.0/29`, which homelab advertises as a subnet route
(`modules/services/infra/tailnet-access/tailnet-access.n.nix`).

| Piece | What it does with the audience IP |
| --- | --- |
| Traefik | One entrypoint per audience IP, carrying only that audience's routers |
| Headscale | Grants `tcp:443` on each audience IP to its groups; you get all of them |
| dns-updater | Publishes `<svc>.fedeizzo.dev` → the service's audience IP |
| Firewall | Accepts the audience IPs only from `tailscale0` and `lo` |

The tailnet decides who reaches which IP; Traefik only routes. Processes on homelab reach the same
IPs over `lo`.

- `fi.tailnet.groups` lists the groups for other people, keyed by Authentik group, with their
  members by Authentik username.
- `fi.tailnet.audiences` maps each set of groups to its IP. The default `"" = "10.254.254.1"` is
  you alone. A service with a new set of groups needs a new entry; an assertion reports it.
- To revoke a person: remove them from `fi.tailnet.groups`, deploy, and delete their nodes on
  homelab (`headscale nodes list --user <name>`, `headscale nodes delete -i <id>`).

## Exposed services and DNS

A service with `isExposed = true` is served on Traefik's `websecure` entrypoint, bound to
`192.168.1.65:443`; the router forwards port 443 to it. Certificates come from Let's Encrypt through
the Cloudflare DNS challenge.

dns-updater (`modules/services/infra/traefik/`) writes the Cloudflare records for the `fedeizzo.dev`
zone: exposed names point at the public IP, internal names at their audience IP. Internal names
therefore resolve anywhere but answer only on the tailnet.

Headscale pushes no DNS server (`override_local_dns = false`), and servers run with
`--accept-dns=false`: every node keeps its own resolver. On the LAN, homelab's firewall opens only
`tcp:443` (Traefik) and `udp:53` (blocky) on `eth0`.
