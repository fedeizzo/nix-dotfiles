# MCP TODO

## Authentik OAuth (MCP authorization spec)

Goal: expose MCP endpoints with real OAuth instead of LAN-only access, using Authentik as the authorization server.

- [ ] **Upgrade Authentik to >= 2026.8.0.** Dynamic client registration (RFC 7591) lands there; nixpkgs is currently pinned to 2026.5.6. See https://docs.goauthentik.io/add-secure-apps/providers/oauth2/dynamic-client-registration
- [ ] **Decide on client registration.** Authentik's registration endpoint requires a Bearer token with a DCR scope, but MCP clients expect anonymous registration. Options:
  - Pre-registered client: one OAuth2 provider for MCP, client ID configured in Claude Code / Open WebUI. Verify both clients accept a static client ID.
  - Client ID Metadata Documents (CIMD): reportedly preferred by the 2026-07-28 MCP spec over DCR. Confirm against the spec and check Authentik support.
- [ ] **Resource-server layer in front of mcp-proxy.** Stock servers and mcp-proxy don't validate tokens. It must:
  - Serve `/.well-known/oauth-protected-resource` (RFC 9728) pointing at Authentik.
  - Return `401` with `WWW-Authenticate: Bearer resource_metadata=...` when the token is missing or invalid.
  - Validate Authentik JWTs (issuer, audience = the MCP resource, signature via JWKS).
  - Candidates: Traefik JWT/OIDC plugin + static metadata route, `pkgs.mcp-gateway` (check whether it supports resource-server auth), or a small Rust/Go shim.
- [ ] **Do not use `authType = "proxy"`.** Forward auth redirects to a browser login, which MCP clients cannot follow.
- [ ] Once auth is in place, consider `isExposed = true` and wire the endpoints into Claude Code (`modules/dev/claude/claude.h.nix`) and Open WebUI.

## Other follow-ups

- [ ] Uptime monitoring: Gatus probes `/`, which 404s on mcp-proxy. Add a per-service health path to `fi.services` / Gatus (mcp-proxy has `/status`) and re-enable `shouldMonitorUptime`.
- [ ] Stateful servers (e.g. memory): `DynamicUser` keeps state in `/var/lib/private/mcp-<name>`; add `toPersist`/`toBackup` for them on the ephemeral root.
- [ ] More servers from nixpkgs: `mcp-searxng`, `forgejo-mcp`.
- [ ] Remaining hardening: `MemoryDenyWriteExecute` per server (`allowJit` opt-out), `~@resources` + `SystemCallErrorNumber=EPERM`, `PrivateIPC`, `ProcSubset=pid`.
- [ ] `nixos` (internet mode) can reach any public host; per-domain allow-list needs a forward proxy (squid + `HTTPS_PROXY`).
