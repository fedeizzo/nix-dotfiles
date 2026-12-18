# AGENTS.md

Rules for agents working in this repository, and the module architecture. Documentation for
humans and agents is indexed in [docs/README.md](docs/README.md); its writing rules are in
[docs/AGENTS.md](docs/AGENTS.md).

## Version Control (Jujutsu)

- Use Jujutsu (`jj`) for status, history, diffs, commits, and change management. Do not use Git commands for routine repository work.
- Run `jj status` and `jj diff` before editing to understand existing changes. Use `jj log` to inspect history.
- Preserve unrelated working-copy changes. Do not abandon, squash, rebase, or otherwise rewrite existing changes unless explicitly requested.
- Commit only when requested. Review the diff first, then use `jj commit -m "type(scope): short description"` with a one-line conventional commit message. Scope is optional.
- Use `jj describe -m "..."` when asked to name or update the description of the current change without creating a new working-copy change.
- Do not create or move bookmarks, push, or merge changes without authorization for that action. A request to commit does not authorize pushing.
- After committing, check the resulting working-copy state and report the commit ID and description. Never claim a commit succeeded if the command failed.

## Code Search

- Use `rg` (ripgrep), never `grep -r`. Plain `grep -r` scans everything and can hang on binary/huge directories.
- Always exclude heavy directories. Use this pattern:

  ```bash
  rg -n --glob '!.jj/' --glob '!.codegraph/' --glob '!.direnv/' --glob '!.pytest_cache/' --glob '!.ropeproject/' --glob '!**/__pycache__/' <pattern> [path]
  ```

- `rg` respects `.gitignore` and auto-excludes `.git/`, but `.jj/`, `.codegraph/`, `.pytest_cache/`, and `.ropeproject/` are NOT ignored and must be excluded explicitly on every search.
- Prefer searching `modules/` directly when the scope is known.

## Module Architecture

`flake.nix` uses flake-parts with import-tree: every `.nix` file under `modules/` is loaded as a
flake-parts module, with no registration. Each file declares:

1. **`flake-file.inputs.<name>`**: the external flakes it needs. `flake.nix` is generated from
   these (`gen-flake`); never edit `flake.nix` by hand.
2. **`flake.modules.<platform>.<name>`**: the module itself.

```nix
# modules/apps/voxtype.h.nix
{
  flake-file.inputs.voxtype.url = "github:peteonrails/voxtype/v1.1.1-rc4";

  flake.modules.homeManager.voxtype = { pkgs, inputs, ... }: {
    imports = [ inputs.voxtype.homeManagerModules.default ];
    programs.voxtype = { enable = true; /* ... */ };
  };
}
```

| Key | Platform | Purpose |
|-----|----------|---------|
| `flake.modules.nixos.<name>` | NixOS | System-level config |
| `flake.modules.homeManager.<name>` | Home Manager | User-level config |
| `flake.modules.darwin.<name>` | macOS | nix-darwin config |

Modules receive `{ pkgs, pkgs-unstable, lib, inputs, config, username, hostname, ... }`. One
feature can define several platforms in one file (`.nh.nix`). A module does nothing until a host
or user imports it.

The repository follows the dendritic pattern; the aspect patterns a new feature can use are
listed in [docs/adding-a-module.md](docs/adding-a-module.md).

## File Locations

| Path | Purpose |
|------|---------|
| `modules/hosts/<host>/` | Host configurations: `configuration.n.nix`, `system/`, `users/` |
| `modules/system/` | NixOS system config (boot, storage, networking, nix, security, users) |
| `modules/services/` | homelab services: `infra/`, `apps/`, `ai-workflows/`, `observability/`, `security/`, `home/` |
| `modules/apps/` | Desktop apps; `desktop-environment/` holds Niri and DMS |
| `modules/cli/` | Shell and CLI tools |
| `modules/dev/` | Development and AI tooling |
| `modules/profiles/{personal,work}/` | `profile-personal` / `profile-work`: settings that differ per profile |
| `modules/core/` | Shared helpers (`lib.nix`) and base Home Manager modules |
| `modules/system/nix/flake/` | Flake outputs: devshell, deploy-rs nodes, git hooks, topology |

Hosts:

| Host | Output | File |
|------|--------|------|
| homelab | `nixosConfigurations.homelab` | `modules/hosts/homelab/configuration.n.nix` |
| forge | `nixosConfigurations.forge` | `modules/hosts/forge/configuration.n.nix` |
| kronos | `nixosConfigurations.kronos` | `modules/hosts/kronos/configuration.n.nix` |
| oven (x1-nano) | `nixosConfigurations.oven` | `modules/hosts/x1-nano.d/configuration.n.nix` |
| MacBook | `darwinConfigurations.COMP-LNY95W42WQ` | `modules/hosts/macbook.d/configuration.nix` |
| work workspace | `homeConfigurations."bits@datadog-workspace"` | `modules/hosts/datadog-workspace/configuration.h.nix` |

## Composing Modules

A host defines its configuration with the `mkNixos` factory (`modules/core/lib.nix`) and a
module that imports features. `mkNixos` passes the same `specialArgs` to every host and imports
the `fleet` constants (`modules/core/fleet.nix`: the servers and their tailnet addresses, read as
`config.fleet` at flake level and `config.fi.fleet` in NixOS modules):

```nix
# modules/hosts/x1-nano.d/configuration.n.nix
flake.nixosConfigurations.oven = self.lib.mkNixos {
  hostname = "oven";
  username = "oven";
  module = "x1-nano"; # defaults to hostname
};

flake.modules.nixos.x1-nano = {
  imports = [
    inputs.self.modules.nixos.boot
    inputs.self.modules.nixos.networking
    # ...
  ];
};
```

Users import Home Manager modules by name:

```nix
# modules/hosts/x1-nano.d/users/oven.n.nix
users.${username}.imports = with inputs.self.modules.homeManager; [
  desktop-environment
  voxtype
  zed
  # ...
];
```

Services on homelab also declare an `fi.services` entry, which drives Traefik, DNS, the dashboard,
uptime checks, persistence and backups. See [docs/adding-a-module.md](docs/adding-a-module.md).

## Naming Conventions

| Suffix | Meaning |
|--------|---------|
| `.h.nix` | Home Manager module |
| `.n.nix` | NixOS module |
| `.nh.nix` | Both NixOS and Home Manager |
| `.d.nix` | Darwin module |
| `<name>-<scope>-secrets.yaml` | sops file; the scope picks the age key ([docs/secrets.md](docs/secrets.md)) |

## Documentation

- Update the page that owns a behavior in the same change ([docs/AGENTS.md](docs/AGENTS.md)).
- Open ideas go in [docs/backlog.md](docs/backlog.md); rationale in
  [docs/decisions.md](docs/decisions.md).
- Notes for one host or module stay next to its code, such as
  `modules/hosts/homelab/DISASTER_RECOVERY.md`.
