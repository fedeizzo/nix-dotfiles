# Operate the hosts

Switch the local machine, deploy the servers, update flake inputs and roll back. Every command
below is in the devshell (`direnv allow`, then `menu`), defined in
`modules/system/nix/flake/devshells.nix`.

## Local machine

| Command | Does |
| --- | --- |
| `update` | `nh os switch`: builds and activates the current host from `~/nix-dotfiles` |
| `clean` | `nh clean all`: removes old generations and collects garbage |

nh also cleans on a timer (`modules/cli/nh.n.nix`, keeps 3 generations and anything newer than
4 days). The MacBook uses `darwin-rebuild` instead (see [install](install.md#macbook-nix-darwin)).

## Servers

homelab, forge and kronos are deployed with [deploy-rs](https://github.com/serokell/deploy-rs).
The nodes are generated from the fleet constants (`modules/core/fleet.nix`) in
`modules/system/nix/flake/deployments.nix`: root over SSH, build on the target
(`remoteBuild = true`), with magic rollback.

| Command | Does |
| --- | --- |
| `deploy-homelab`, `deploy-forge`, `deploy-kronos` | Deploy one host and activate it now |
| `deploy-all` | Deploy homelab, forge and kronos in order; stops on the first failure |
| `deploy-homelab-boot`, `deploy-all-boot` | Deploy, but activate on the next boot |
| `deploy-homelab-unsafe` | Deploy homelab with every rollback disabled |

**Magic rollback**: after activation, deploy-rs must reach the host again over SSH within its
timeout, or the host returns to the previous generation by itself. A change that breaks SSH or the
network is undone without console access.

> **Warning:** `deploy-homelab-unsafe` turns magic rollback off. Use it only when the rollback
> itself is the problem (for example, a change that takes longer than the timeout to settle), and
> keep the PiKVM at hand.

Use the `-boot` variants for kernel, bootloader or disk changes: they take effect at a reboot you
choose. Servers share build results through harmonia
(`modules/system/nix/shared-builds.n.nix`), so `deploy-all` builds a shared derivation once.

The laptop (oven) sends its builds to forge as the `nixremote` user
(`modules/system/nix/remote-builds.n.nix`). forge downloads inputs from the caches itself, and
oven builds locally when forge is unreachable. Deploy forge before the first oven rebuild that
uses it. To build locally on purpose, pass `--builders ''` to `nixos-rebuild` or `nix build`.

Servers also collect garbage daily, keeping 10 days (`modules/system/server.n.nix`).

## Flake inputs

`flake.nix` is generated: each module declares its inputs with `flake-file.inputs.<name>`.

| Command | Does |
| --- | --- |
| `update-input` | Pick inputs with fzf, update them in `flake.lock`, regenerate `flake.nix` |
| `gen-flake` | Regenerate `flake.nix` from the modules |
| `refresh` | Regenerate `flake.nix` and reload the devshell |

Run `gen-flake` after adding or removing a `flake-file.inputs` line; don't edit `flake.nix` by hand.

## Rolling back

- **Deploy failed to come back**: magic rollback reverts it automatically.
- **Bad generation that boots**: on the host, `nixos-rebuild switch --rollback`, or redeploy the
  previous revision.
- **Bad generation that doesn't boot**: pick an older generation in the boot menu (PiKVM for the
  servers).
- **Lost data or disk**: [homelab disaster recovery](../modules/hosts/homelab/DISASTER_RECOVERY.md).

## Low memory

On every server, `earlyoom` (`modules/system/server.n.nix`) kills one process when less than 768 MiB
is available, the largest `gufo` first. See what it killed:

```sh
journalctl -u earlyoom | grep -i sending
```

## Logs

Every server ships its journal to Loki on homelab (`modules/services/observability/loki/`), kept for
30 days on `/data`. Kernel audit records are left out; read those with `journalctl _TRANSPORT=audit`
on the host. Search the rest in Grafana (Explore, data source "Loki"), or on homelab:

```sh
logcli query --since=1h '{host="forge", unit="llama-swap.service"}'
logcli query --since=24h '{level=~"error|crit|alert|emerg"}'
```

While homelab is down the other servers keep their logs in the local journal and send them later.

## Alerts

Grafana watches the servers' metrics and logs and sends to the `alerts` topic on ntfy, like Gatus. The
rules are in `modules/services/observability/grafana/alerts.n.nix`: failed units, restart loops,
out-of-memory kills, amdgpu faults, disks over 95%, and a server that stops sending logs. Grafana and
ntfy run on homelab, so nothing is sent while homelab is down.

To silence one for a while, add a silence in Grafana (Alerting). To change one, edit the file: rules
provisioned from it are read-only in Grafana.

## Repository checks

| Command | Does |
| --- | --- |
| `validate-aspects` | Checks the dendritic module conventions (`scripts/validate-aspects.py`) |
| `list-modules` | Lists the modules a host evaluates |
| `topology` | Builds the nix-topology SVGs; copy them to `assets/` |

Pre-commit hooks (`modules/system/nix/flake/git-hooks.nix`) refuse unencrypted sops files and
private keys, and run linters on commit.
