# Add a module

Add an app, a server service or a host. The module pattern itself (file suffixes,
`flake.modules.<platform>.<name>`, `flake-file.inputs`) is in [`AGENTS.md`](../AGENTS.md); this
page covers where a module goes and what a service must declare.

## Where it goes

| Kind | Path | Imported by |
| --- | --- | --- |
| Desktop app | `modules/apps/<name>.h.nix` | a user's `imports` in `modules/hosts/<host>/users/` |
| CLI tool | `modules/cli/<name>.h.nix` | a user's `imports` |
| Development tooling | `modules/dev/` | a user's `imports` |
| Personal or work variant of a setting | `modules/profiles/{personal,work}/` | adds to `profile-personal` / `profile-work` |
| System setting | `modules/system/<area>/<name>.n.nix` | a host's `imports` |
| Server service | `modules/services/<area>/<name>/<name>.n.nix` | `modules/hosts/homelab/configuration.n.nix` |

`modules/` is loaded with import-tree: every `.nix` file is read, so a new file needs no
registration. A module does nothing until a host or user imports it.

After adding a `flake-file.inputs` line, run `gen-flake` (see [operations](operations.md)).

## Picking an aspect pattern

Features follow the aspect patterns of
[Dendritic Design with Flake Parts](https://github.com/Doc-Steve/dendritic-design-with-flake-parts/wiki/Dendritic_Aspects).
Before writing one, pick the pattern that fits:

| Pattern | Use it when | Example here |
| --- | --- | --- |
| Simple | One feature, one or more platforms, no dependencies | `modules/cli/git.h.nix` |
| Multi context | A NixOS or Darwin feature also needs Home Manager config | `modules/apps/vicinae/vicinae.nhd.nix` |
| Inheritance | Building on existing features | `modules/dev/ai-tools.h.nix` (`ai-light` + `ai-heavy`) |
| Conditional | Parts depend on the platform or another option | `modules/profiles/personal/herdr-app.h.nix` |
| Collector | Several files add to one aspect | `profile-personal` in `modules/profiles/personal/` |
| Constants | Values shared by many features | `fleet` in `modules/core/fleet.nix`, `chatModels` and `decisionModels` in `modules/services/ai-workflows/llama-swap/catalog.nix` |
| Factory | Building aspects from parameters | `mkNixos` in `modules/core/lib.nix` |

A service on homelab also adds an `fi.services` entry (below): many aspects read that one list.

## Server services and `fi.services`

Every service on homelab adds an entry to `fi.services` (`modules/services/fi-services.n.nix`).
That one entry drives the reverse proxy, DNS, the dashboard, uptime checks, persistence and
backups:

```nix
fi.services = [
  {
    name = "backrest";            # router name, and the subdomain unless `subdomain` is set
    port = 9898;                  # where the service listens on homelab
    dashboardSection = "Tools";   # Glance section
    authType = "proxy";           # Authentik forward auth in front of it
    toPersist = [ { directory = "/root/.config/backrest"; user = "root"; group = "root"; mode = "u=rwx,g=,o="; } ];
    toBackup = [ "/persist/root/.config/backrest" ];
  }
];
```

| Option | Default | Effect |
| --- | --- | --- |
| `isExposed` | `false` | `true`: reachable from the internet on `websecure`. `false`: tailnet only |
| `authType` | `"none"` | `"proxy"`: Authentik forward auth. Use `"none"` only for services with their own login, or for API clients that can't follow a browser redirect |
| `allowFraming` | `false` | `true`: Traefik sends no `X-Frame-Options`, so any site can embed the service in an iframe. Jellyfin needs it for its LG webOS app |
| `groups` | `[ ]` | Tailnet groups, besides you, that may reach a non-exposed service (see [network](network.md#audiences)) |
| `subdomain`, `pathPrefix`, `extraHosts` | name, none, none | Hostnames and paths the router answers on |
| `toPersist` | `[ ]` | Directories kept across reboots (impermanence) |
| `toBackup` | `[ ]` | Paths added to the restic backups (`modules/hosts/homelab/system/backup.n.nix`) |
| `shouldMonitorUptime`, `shouldBeInDashboard`, `shouldBehindReverseProxy` | `true` | Opt out of Gatus, Glance or Traefik |

> **Warning:** `isExposed = true` with `authType = "none"` puts the service on the internet with
> only its own login in front of it. Check that it has one.

Keep the service listening on `localhost` (`host` defaults to it) and let Traefik reach it. A port
opened in the firewall bypasses Traefik, Authentik and the tailnet audiences.

Anything under the ephemeral root that the service writes and needs after a reboot must be in
`toPersist`; anything you can't recreate must also be in `toBackup`. Secrets: see
[secrets](secrets.md).

## Adding a host

1. Create `modules/hosts/<host>/configuration.n.nix` with
   `flake.nixosConfigurations.<host> = self.lib.mkNixos { hostname = "<host>"; username = "<user>"; };`
   and a `flake.modules.nixos.<host>` that imports the system modules it needs. Copy forge or kronos for a
   server, x1-nano for a laptop.
2. Add its users under `modules/hosts/<host>/users/`.
3. Install it ([install](install.md)), then join it to the tailnet as `tag:server`
   ([disaster recovery, "Server Not on the Tailnet"](../modules/hosts/homelab/DISASTER_RECOVERY.md)).
4. For a server: add it to `fleet.servers` and `fleet.deployOrder` in `modules/core/fleet.nix`
   with its tailnet addresses. That adds its deploy-rs node, its `/etc/hosts` names on every host,
   its harmonia peer and its place in `deploy-all`. Add a `deploy-<host>` command to
   `devshells.nix` if you want one.
