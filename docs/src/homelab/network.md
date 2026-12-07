# Network Topology

This document describes the network topology of the homelab infrastructure and how all machines communicate.

## Overview

The network consists of three main segments:

```
┌─────────────┐          ┌───────────┐          ┌──────────┐
│   Internet  │─────────▶│  Router   │─────────▶│  oven    │
│             │   WAN1   │  (254)    │   eth1   │(laptop)  │
└─────────────┘          │           │          └──────────┘
                         │  eth1     │
                         │           │
                         │   wifi    │
                         │           │
                         ▼           ▼
                  ┌──────────┐  ┌───────────┐
                  │homelab   │  │  Home     │
                  │(65)      │  │  Network  │
                  │          │  │192.168.1.0/24
                  └──────────┘  └───────────┘
```

## Network Segments

### Home Network (192.168.1.0/24)

The primary home network accessible via ethernet and WiFi:

| Host     | IP Address     | Role                    |
|----------|----------------|-------------------------|
| Router   | 192.168.1.254  | Gateway, DHCP server    |
| homelab  | 192.168.1.65   | Framework Desktop server|
| oven     | 192.168.1.67   | ThinkPad X1 Nano laptop |

### Headscale tailnet (100.64.0.0/10)

Remote access goes through a self-hosted Headscale tailnet (`headscale.fedeizzo.dev`, login via
Authentik). Servers join as `tag:server` (homelab also `tag:homelab`); people join with their
Authentik account. A hosted Tailscale tailnet is kept only as a rescue path to the PiKVM.

| Host    | Tailnet IP | Role                                   |
|---------|------------|----------------------------------------|
| homelab | 100.64.0.5 | Headscale, Traefik, audience IPs        |
| forge   | 100.64.0.3 | Compute node                            |
| kronos  | 100.64.0.4 | Compute node                            |
| oven    | 100.64.0.1 | Laptop                                  |

Servers reach each other by MagicDNS (`<host>.ts.fedeizzo.dev`). Details and rationale:
`plan.md` at the repo root.

## Services and Ports

### External Access (via Router → homelab:443)

Services exposed to the internet through `fedeizzo.dev`:

| Service       | Subdomain        | Port  | Authentication |
|---------------|------------------|-------|----------------|
| Authentik     | auth.fedeizzo.dev| 9000  | Yes            |
| Fedeizzo.dev  | fedeizzodev.fedeizzo.dev | 50001 | Yes       |
| Jellyfin      | jellyfin.fedeizzo.dev | 8096 | Yes            |
| Jellyseerr    | jellyseerr.fedeizzo.dev | 5055 | Yes            |
| Nextcloud     | nextcloud.fedeizzo.dev  | 8180 | Yes            |
| Collabora     | collabora.fedeizzo.dev  | 9980 | Yes            |
| Affine        | affine.fedeizzo.dev     | 3010 | Yes            |

### Internal Access (via the tailnet)

Non-exposed services resolve (public DNS) to the IP of their *audience* on homelab's loopback,
advertised to the tailnet as `10.254.254.0/29`. An audience is a set of tailnet groups (the owner
is always included); `fi.services.groups` picks it and `fi.tailnet.audiences` maps it to an IP.
Headscale grants each group `tcp:443` to its audience IPs only. Default: owner only,
`10.254.254.1`.

## Reverse Proxy (Traefik)

Entrypoints:

- **websecure** (192.168.1.65:443): exposed services (internet via router port forward).
- **tailnet-<audience>** (10.254.254.N:443): internal services of that audience.
- **metrics** (127.0.0.1:8082): Prometheus only.

The dashboard is served at `traefik.fedeizzo.dev` (owner audience, behind Authentik).
Let's Encrypt certificates are obtained via Cloudflare DNS challenge.

## Firewall

1. Only accept connections on necessary ports.
2. websecure only on the ethernet address (192.168.1.65).
3. Audience IPs (10.254.254.0/29) only from `tailscale0` and `lo`.
