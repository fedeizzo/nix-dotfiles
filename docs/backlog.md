# Backlog

Open ideas and TODOs, grouped by area. Delete an item when it's done.

## Servers

### Split services between homelab and forge
forge takes the AI work: llama-swap, lemonade, the speech-to-text backends and immich ML. homelab
keeps the stateful apps (postgres, nextcloud, paperless, authentik). Traefik on homelab stays the
single entry point and proxies the AI subdomains to forge, so each host has all its memory for its
own job.

### One model across two hosts (llama.cpp RPC)
forge runs `rpc-server`, and llama-swap on homelab adds `--rpc forge:50052` to large models so
their weights span both machines (for example, big MoE models at Q4). Use the direct USB4 link
(`modules/system/hardware/usb4-rdma.n.nix`) rather than Ethernet.

### Failover between homelab and forge
- A second blocky instance on forge keeps DNS up while homelab reboots.
- Each host's Gatus monitors the other.
- Gatus checks for Headscale and for each server's tailnet IP.

### Boot hardening
LUKS is unlocked by the TPM, bound to PCR 7. While Secure Boot is off, PCR 7 doesn't tell this
system from any other OS booted on the machine. Next step: lanzaboote (Secure Boot), then re-enroll
bound to PCR 7 plus 11 or a signed PCR policy.

### forge BIOS
Set the iGPU UMA frame buffer from 2 GiB to the minimum (512 MiB), as on homelab and kronos.
`amdgpu.gttsize` already lets the GPU use almost all RAM dynamically; the carve-out only hides
memory from the OS. Then set `fi.strix-halo.gpuMemoryMiB` to the new MemTotal minus 4096 MiB.

### Network map
Add forge and kronos to nix-topology (`modules/system/nix/flake/topology.nix`), then regenerate
`assets/`.

### Embedded DERP
Optional: run Headscale's embedded DERP relay on homelab. Needs UDP 3478 forwarded on the router.

## Security

The static review of homelab (December 2026) left these open; check each against the current
configuration before working on it:

- Services that bypass Traefik: host networking, wildcard binds, LAN firewall exceptions,
  Docker-published ports.
- The `mixer` account is root-equivalent (Docker, wheel/doas, Nix trusted user).
- Password verifiers and a Grafana secret committed as plain Nix strings.
- OCI images on mutable tags, not pinned by `flake.lock`.
- A compromised homelab can delete both its local and its remote backup history.
- Traefik's insecure API and wildcard metrics listener.
- Mosquitto allows anonymous read and write on every topic.
- Grafana OAuth allows insecure email lookup.

## MCP

Goal: expose the MCP endpoints with real OAuth instead of tailnet-only access, with Authentik as
the authorization server.

- Upgrade Authentik to 2026.8.0 or later, for dynamic client registration (RFC 7591).
- Decide on client registration: a pre-registered client ID in Claude Code and Open WebUI, or
  Client ID Metadata Documents. Authentik's registration endpoint needs a bearer token, but MCP
  clients expect anonymous registration.
- Add a resource-server layer in front of mcp-proxy: serve `/.well-known/oauth-protected-resource`
  (RFC 9728), return `401` with `WWW-Authenticate: Bearer resource_metadata=...`, validate
  Authentik JWTs. Candidates: a Traefik JWT plugin, `pkgs.mcp-gateway`, or a small shim. Don't use
  `authType = "proxy"`: MCP clients can't follow a browser login.
- Then consider `isExposed = true` and wire the endpoints into Claude Code
  (`modules/dev/claude/claude.h.nix`) and Open WebUI.
- Uptime: Gatus probes `/`, which returns 404 on mcp-proxy. Add a per-service health path to
  `fi.services` (mcp-proxy has `/status`) and re-enable `shouldMonitorUptime`.
- Stateful servers (for example, memory) keep state in `/var/lib/private/mcp-<name>`: add
  `toPersist` and `toBackup`.
- More servers from nixpkgs: `mcp-searxng`, `forgejo-mcp`.
- Hardening: `MemoryDenyWriteExecute` per server (with an `allowJit` opt-out),
  `~@resources` with `SystemCallErrorNumber=EPERM`, `PrivateIPC`, `ProcSubset=pid`.
- The `nixos` server (internet mode) can reach any public host; a per-domain allow-list needs a
  forward proxy (squid with `HTTPS_PROXY`).

## Open WebUI

Features to try (Open WebUI 0.11.4):

- Tools and MCP: let models call homelab services (Home Assistant, Paperless, Outline, Nextcloud).
- Calendar: bridge the Nextcloud calendar through a tool or MCP server (no CalDAV sync upstream).
- Automations: scheduled prompts, for example a morning brief with web search.
- Custom models, knowledge collections (embedded with `embeddinggemma-2`), skills and memories.
- Hide non-chat models from the picker (`embeddinggemma-2`, ASR/TTS, image, `forge/*` peers).
- Notes, folders, the Pyodide code interpreter, channels (`ENABLE_CHANNELS`).
- Voice and call mode: blocked on gufo STT upload limits (gufo-org/gufo#1418).
- Image generation: after deploy, run `systemctl start gufo-model-sync`, then enable it in
  Admin → Settings → Images.
- Fail evaluation when a model ID in `open-webui.n.nix` (task, embedding, STT, TTS, image) is
  missing from `services.llama-swap.settings.models`.

## Reading

Similar NixOS homelab setups worth comparing:

- [truxnell/nix-config](https://truxnell.github.io/nix-config/): impermanence, restic to B2,
  per-service backup declarations.
- [JManch/nixos](https://github.com/JManch/nixos): restic module with failure notifications.
- Swarsel/.dotfiles: two servers plus MicroVMs.
- [NotAShelf: impermanence](https://notashelf.dev/posts/impermanence): encryption, btrfs snapshots,
  disaster recovery.
- [Guekka: NixOS as a server](https://guekka.github.io/nixos-server-1/).
