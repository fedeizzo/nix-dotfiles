# Migration to Headscale

Replace the `wg0` hub (homelab `192.168.7.1`) with a self-hosted Headscale tailnet for every
machine: servers (homelab, forge, kronos), laptops, MacBook and phone. `wg0` stays up in parallel
until the last phase, so every phase can be deployed on its own.

## Why

- `wg0` is in `trustedInterfaces` on homelab: any peer reaches every port, the desktop PC (NAT
  rule) and forge/kronos (LAN routes). A guest on `wg0` would get everything.
- Server-to-server traffic (llama-swap peers, collie, harmonia) runs in clear on the LAN and is
  filtered only by source IP, which anything on the LAN can spoof.
- Headscale gives per-user/per-tag ACLs (default deny), easy device onboarding, MagicDNS, and lets
  a friend reach one service on homelab without seeing anything else.

## Design

- Headscale runs on homelab behind Traefik (`headscale.fedeizzo.dev`), login through Authentik OIDC.
- Servers join as `tag:server` with pre-auth keys from sops; clients join as the owner user.
- No tailnet IP is written in the config. Headscale assigns addresses from `100.64.0.0/10` and
  keeps them while a node stays registered; homelab's address is read at runtime with
  `tailscale ip -4` wherever it's needed. The ACL refers to nodes by user and tag, never by IP.
- Internal service names work as today: `dns-updater` publishes them in public DNS pointing at
  homelab's tailnet IP (instead of `192.168.7.1`), so they're reachable only on the tailnet. No
  MagicDNS on clients.
- Internal services per audience (`modules/services/infra/tailnet-access/`): an audience is a
  set of tailnet groups (owner always included) with a fixed IP on homelab's loopback
  (`fi.tailnet.audiences`, default `""` = owner only = `10.254.254.1`). homelab advertises
  `10.254.254.0/29` as a subnet route (auto-approved for `tag:homelab`).
  - Traefik: one entrypoint per audience IP, carrying only that audience's routers.
  - Headscale grants: owner → every audience IP, each group → the audiences it belongs to;
    `tcp:443` only. The tailnet decides who reaches which IP; Traefik only routes.
  - DNS (`dns-updater`): `<svc>.fedeizzo.dev` → its audience IP (static, no runtime lookup).
  - homelab's own processes and host-network containers reach the audience IPs locally (lo).
  - Firewall: audience IPs only from `tailscale0` and `lo`.
  - Clients need routes: Android by default, Linux `--accept-routes`.
  - `fi.services.groups` = the groups a service is shared with; a new set of groups needs a new
    entry in `fi.tailnet.audiences` (assertion). Friends: `fi.tailnet.groups`.
- Server-to-server links (llama-swap peers, collie, restic, harmonia) use MagicDNS names over the
  tailnet. The ACL keeps today's access: only `tag:homelab` reaches the auth-less services on
  forge/kronos; harmonia is open between all `tag:server` nodes.
- The existing hosted Tailscale tailnet stays as an out-of-band rescue path to the PiKVM. Devices
  switch to it (`tailscale switch`) only when homelab is down; one tailnet is active at a time.

### Risk accepted

- Headscale has no Tailnet Lock: whoever controls it controls who joins the tailnet.
- If homelab is down and a node restarts, that node can't fetch its peer list until homelab is back.
  Almost all server-to-server traffic goes through homelab anyway, so the impact is small.

## Phase 0: decisions

1. Resolved: the x1-nano's Tailscale is on a personal hosted tailnet (`federico.izzo99@`) with
   `oven`, `pikvm` and `pixel-10-pro`. It stays, as a rescue path independent of homelab:
   - PiKVM remains on the hosted tailnet only, reachable even when homelab (and Headscale) is down.
   - Laptop and phone keep the hosted account as a second login and switch to it with
     `tailscale switch` only when homelab is down. Headscale is their default.
   - Hosted tailnet ACL: owner-only.
2. Resolved: servers reach each other by MagicDNS name (`<host>.ts.fedeizzo.dev`), so no tailnet
   IP is written anywhere. Only servers accept tailnet DNS (`--accept-dns=true` in the
   `tailscale-server` module); clients keep `--accept-dns=false`.

## Phase 1: Headscale on homelab (done)

3. New module `modules/services/infra/headscale/headscale.n.nix`:
   - `services.headscale` listening on localhost; gRPC admin API and metrics on localhost only.
   - `fi.services` entry `headscale`: `isExposed = true`, `authType = "none"` (Authentik
     forward-auth would break the clients).
   - DNS: push homelab's blocky as nameserver, plus the internal `fedeizzo.dev` names.
   - Relays: Tailscale's public DERP servers.
4. Authentik: OIDC provider and application for Headscale, limited to a `tailnet-users` group.
5. ACL policy as a file in the Nix config (owner user, `tag:server`), default deny.
6. Persist `/var/lib/headscale` in `/persist` and add it to the restic backup (database and server
   private key).
7. Deploy homelab; check `https://headscale.fedeizzo.dev` from outside the LAN.

## Phase 2: servers join (done)

8. No auth key in the repo: each server joins once by hand with
   `tailscale up --login-server=https://headscale.fedeizzo.dev --accept-dns=false` (browser login
   through Authentik), then `headscale nodes tag -i <id> -t tag:server` on homelab. Steps are in
   `DISASTER_RECOVERY.md` ("Server Not on the Tailnet").
9. Shared `tailscale-server` module (`modules/system/networking/tailscale-server.n.nix`):
   `services.tailscale` with `openFirewall`, `/var/lib/tailscale` persisted. Imported on homelab,
   forge and kronos.
10. Deploy all three; check that they reach each other on their tailnet IPs.

## Phase 3: clients join (done, `wg0` still up)

11. Phone: in the Tailscale app, add a second account with a custom login server (Headscale), sign
    in through Authentik, and make it the active one.
12. Laptops: `tailscale login --login-server https://headscale.fedeizzo.dev` adds Headscale as a
    second account next to the hosted one; keep Headscale active.
13. MacBook: stays off the personal tailnet (work machine). XPS 9510 and Samsung S24 are retired;
    their `wg0` peers go away in Phase 5.
14. Rescue test: on the laptop, `tailscale switch` to the hosted account, open the PiKVM, switch back.
    PiKVM is not touched.

## Phase 4: move services to the tailnet (done)

15. Per-audience access as described in the design (owner audience first, then groups). Verify
    the route is approved (`headscale nodes list-routes`), clients reach their audience IP and not
    others, and Gatus / Collabora / bookbridge on homelab still work.
16. `dns-updater`: internal names → their audience IP (`host=ip` pairs), switched on deploy.
17. Nextcloud `trusted_proxies`: replace `192.168.7.1` with the tailnet range `100.64.0.0/10`.
18. forge and kronos: replace the `-s 192.168.1.65` iptables rules with
    `networking.firewall.interfaces.tailscale0.allowedTCPPorts`; point homelab's llama-swap peers
    (`modules/hosts/homelab/system/llama-swap.n.nix`) and collie (`modules/dev/herdr/collie.nh.nix`)
    over the tailnet (addressing decided in step 2). This closes `forge-ideas.md` item 7.
19. Harmonia (`modules/system/nix/shared-builds.n.nix`) moved to the tailnet too (MagicDNS names).
20. Check every internal service from the phone and a laptop over the tailnet.

## Phase 5: retire `wg0` (done)

21. Remove the `wg0` interface and peers (`modules/hosts/homelab/system/wireguard.n.nix`),
    `trustedInterfaces = [ "wg0" ]`, the NAT and desktop-PC forwarding rules, and the router's port
    forward for UDP 51821.
22. Desktop PC: if remote access is still needed, advertise `192.168.1.254/32` as a subnet route
    from homelab and allow it in the ACL.
23. Clean up `wg0` leftovers: `systemConstants.wireguard`, nix-topology `wg0` entries, the
    `192.168.7.1 homelab` hosts entry (`modules/system/networking/networking.n.nix`), and the
    `wg0` reference in the mcp module's `RestrictNetworkInterfaces`. Keep the hosted tailnet
    (rescue path, step 1).

## Phase 6: hardening and extras

24. Traefik rate-limit middleware on the Headscale router; follow Headscale releases.
25. Gatus checks: Headscale up, each server's tailnet IP reachable.
26. Optional: Headscale's embedded DERP on homelab (needs UDP 3478 forwarded on the router).
27. Update `modules/hosts/forge/forge-ideas.md` items 4 (network map) and 7 (collie hardening).
