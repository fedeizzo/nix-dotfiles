# Nix dotfiles

## Devices

- Homelab (`homelab`): Framework Desktop
- Compute node (`forge`): GMKtec EVO-X2 (Strix Halo)
- Compute node (`kronos`): GMKtec EVO-X5 Pro (Strix Halo, 192 GB)
- Personal laptop (`oven`): Thinkpad X1 Nano
- Work laptop: Macbook Pro M1 Max

## Topology
<img src="./assets/main.svg" width="400px" style="display: block; margin-left: auto; margin-right: auto;" />

<img src="./assets/network.svg" width="400px" style="display: block; margin-left: auto; margin-right: auto;" />

## Repository structure
- [modules](modules/): flake-parts modules, loaded with import-tree (see [AGENTS.md](AGENTS.md)).
  - [hosts](modules/hosts/): per-host configurations.
  - [system](modules/system/), [services](modules/services/), [apps](modules/apps/), [cli](modules/cli/), [dev](modules/dev/), [profiles](modules/profiles/), [core](modules/core/): shared NixOS and Home Manager modules.
- [overlays](overlays/): package overlays.
- [scripts](scripts/): system management scripts.
- [assets](assets/): wallpapers and topology images.
- [docs](docs/): documentation.

## Usage
You can use [direnv](https://direnv.net/) to easily manage the flake contained in the repository.

After executing `direnv allow`, you should have a shell powered by [devshell](https://numtide.github.io/devshell/) and by running `menu` you have an help message.

```sh
menu
```

The menu groups the commands defined in `modules/system/nix/flake/devshells.nix`:

- System administration: `update`, `clean`, `update-input`, `refresh`, `secrets`.
- Remote administration: `deploy-homelab`, `deploy-forge`, `deploy-kronos`, `deploy-all`,
  `deploy-all-boot`, `deploy-homelab-boot`, `deploy-homelab-unsafe`.
- Repository administration: `topology`, `validate-aspects`, `list-modules`, `gen-flake`.

## Installation
See [docs/install.md](docs/install.md) for NixOS hosts (nixos-anywhere + disko) and the MacBook
(nix-darwin). The rest of the documentation is indexed in [docs/README.md](docs/README.md).
