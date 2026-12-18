# Install a host

Install a NixOS host over SSH with nixos-anywhere and disko, unlock its disk with the TPM, and
bootstrap the MacBook with nix-darwin.

The NixOS hosts use **ephemeral root** (`modules/system/storage/ephemeral-root.n.nix`): the root
btrfs subvolume is wiped at every boot, and only what impermanence lists under `/persist` survives.

## NixOS with nixos-anywhere
[nixos-anywhere](https://github.com/nix-community/nixos-anywhere) installs a host over SSH from another machine. It partitions the target disk with the host's [disko](https://github.com/nix-community/disko) layout, installs the flake configuration, and reboots. Nothing has to be typed on the target besides enabling SSH.

> **Warning:** nixos-anywhere erases the target disk. The disk comes from `disko.devices.disk.main.device` (`/dev/nvme0n1` for the hosts using `ephemeral-root`).

### 1. Prepare the target
Boot the [NixOS installer ISO](https://nixos.org/download/#nixos-iso) and give root your SSH key (or set a password with `passwd`):

```sh
# on the target
mkdir -p /root/.ssh && curl -L https://github.com/fedeizzo.keys > /root/.ssh/authorized_keys
```

Check it from the installing machine with `ssh root@<ip> lsblk`, and make sure the disk shown is the one disko will wipe.

### 2. Prepare the keys (outside the repository)
Hosts using `ephemeral-root` encrypt the disk with LUKS. Hosts with sops secrets also need an age key. forge and kronos use homelab's age key (see [secrets](secrets.md)): put a copy of it under `~/<host>-extra/var/lib/sops/keys.txt` instead of generating a new one. Both keys stay out of the repository.

```sh
# LUKS passphrase, keep a copy in the password manager.
# No trailing newline: disko strips it when formatting, so a file ending in one
# no longer matches the LUKS key. `echo` and editors like vim add one; this doesn't,
# and `read -s` keeps the passphrase off the screen and out of shell history (zsh syntax).
read -rs "pass?LUKS passphrase: " && printf '%s' "$pass" > ~/<host>-luks.key && chmod 600 ~/<host>-luks.key; unset pass

# sops age key (only for hosts with sops secrets): everything under <host>-extra/ is copied to the same path on the target
mkdir -p ~/<host>-extra/var/lib/sops && chmod 700 ~/<host>-extra/var/lib/sops
age-keygen -o ~/<host>-extra/var/lib/sops/keys.txt
```

Put the printed public key in `.sops.yaml` and re-encrypt the files the host must read:

```sh
doas env SOPS_AGE_KEY_FILE=/var/lib/sops/keys.txt sops updatekeys -y <path/to/secrets.yaml>
```

The host config tells disko where the passphrase will be at format time (`modules/hosts/forge/system/luks.n.nix`):

```nix
disko.devices.disk.main.content.partitions.luks.content.passwordFile = "/tmp/<host>-luks.key";
```

### 3. Build, then install
Build first, so evaluation and build errors show up before anything is erased:

```sh
nix build .#nixosConfigurations.<host>.config.system.build.toplevel
```

Then install:

```sh
nix run github:nix-community/nixos-anywhere -- \
  --flake .#<host> \
  --phases disko,install \
  --disk-encryption-keys /tmp/<host>-luks.key ~/<host>-luks.key \
  --extra-files ~/<host>-extra \
  root@<ip>
```

Drop `--extra-files` when the host has no age key.

| Flag | Purpose |
|------|---------|
| `--flake .#<host>` | `nixosConfigurations.<host>` to install |
| `--phases disko,install` | The default is `kexec,disko,install,reboot`. `kexec` isn't needed when the target already runs the NixOS installer, and `reboot` is skipped to enroll the TPM first |
| `--disk-encryption-keys <remote> <local>` | Copies the local passphrase file to `<remote>` on the target, where disko reads it. It isn't written to the installed system |
| `--extra-files <dir>` | Copies `<dir>` into the root of the installed system (here: the sops key into the `/var/lib/sops` subvolume) |

By default the closure is built on the local machine and copied to the target.

#### Building on the target
When the target is much more powerful than the installing machine (a Strix Halo node installed from a laptop, like kronos), add `--build-on remote`. The local machine then only evaluates the flake, and the target builds the closure in the installer's RAM-backed store.

```sh
nix run github:nix-community/nixos-anywhere -- \
  --flake .#<host> \
  --build-on remote \
  --phases disko,install \
  --disk-encryption-keys /tmp/<host>-luks.key ~/<host>-luks.key \
  --extra-files ~/<host>-extra \
  root@<ip>
```

The installer's Nix needs two changes first, or the build fails or skips the binary caches. Both live only in the ISO's RAM and are gone on reboot:

- Paths copied from the local machine (flake sources, local `.nix` files) are unsigned, and the installer has `require-sigs = true`, so they are rejected with `lacks a signature by a trusted key`. The `ssh-ng` connection doesn't pass root's trust through.
- The installer only knows `cache.nixos.org`. The caches in `nix.settings` (`modules/system/nix/nix.n.nix`, gufo in `llama-swap.n.nix`) apply to installed systems, not to the ISO, so everything else is rebuilt from source.

```sh
ssh root@<ip> 'cp --remove-destination "$(readlink -f /etc/nix/nix.conf)" /etc/nix/nix.conf \
  && sed -i "s/^require-sigs = true/require-sigs = false/" /etc/nix/nix.conf \
  && cat >> /etc/nix/nix.conf <<EOF
extra-substituters = https://nix-community.cachix.org https://cache.numtide.com https://gufo.cachix.org https://nix-amd-ai.cachix.org
extra-trusted-public-keys = nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= gufo.cachix.org-1:rfZe3n4lHINgyoACKzs5EthIZmBNvEyCCtufUpth0PE= nix-amd-ai.cachix.org-1:F4OU4vw/lV2oiG6SBHZ+nqjl4EFJuqI4X9A7pvaBmhQ=
EOF
systemctl restart nix-daemon'
```

#### Binary caches
- `modules/system/nix/nix.n.nix` sets the substituters of every NixOS host (nix-community,
  cache.nixos.org, numtide); `llama-swap.n.nix` adds gufo. None of them reach the installer ISO,
  which knows only `cache.nixos.org` until you add the others as above.
- `strix-halo.n.nix` sets `nixpkgs.config.rocmSupport = true`, which changes the hashes of ROCm and
  everything built against it, so no public cache has them. Installed servers share builds through
  harmonia (`modules/system/nix/shared-builds.n.nix`), but the installer doesn't use it: a fresh
  Strix Halo install builds a few hundred ROCm derivations on the target.

The trade-off: the remote build runs after disko, so a build error shows up only once the disk is already erased. Evaluation errors still stop the install before anything is touched. Skip the local `nix build` step for this path, and fix and re-run nixos-anywhere if the build fails.

| Flag | Purpose |
|------|---------|
| `--build-on remote` | Builds on the target instead of the local machine. Needs enough RAM on the target for the build, since the installer's `/nix/store` is an overlay on a tmpfs sized to half the RAM |

### 4. Enroll the TPM and reboot
Without enrollment, the LUKS passphrase is asked on the console (PiKVM) at every boot:

```sh
ssh root@<ip> systemd-cryptenroll --tpm2-device=auto --tpm2-pcrs=7 \
  --unlock-key-file=/tmp/<host>-luks.key /dev/disk/by-partlabel/cryptroot
ssh root@<ip> reboot
```

Watch the first boot on the console (PiKVM): the TPM should unlock the disk without a prompt, and the network interface named in the host config (`eno1` on forge, Wi-Fi `wlp99s0` on kronos) should get its address. If the interface has another name, fix it from the console and redeploy.

The target now has the installed system's SSH host key instead of the installer's, so drop the old one:

```sh
ssh-keygen -R <ip> && ssh-keygen -R <host>
```


### 5. Afterwards
Later changes are deployed with deploy-rs: see [operations](operations.md).

## MacBook (nix-darwin)

The MacBook is `darwinConfigurations.COMP-LNY95W42WQ` (`modules/hosts/macbook.d/configuration.nix`).
Homebrew casks and formulas are managed by `modules/apps/brew.d.nix`, so install Homebrew first.

1. Install Nix (the [official installer](https://nixos.org/download/#nix-install-macos)) and
   [Homebrew](https://brew.sh).
2. Clone the repository and run the first switch through the nix-darwin flake:

   ```sh
   sudo nix run nix-darwin -- switch --flake .#COMP-LNY95W42WQ
   ```

3. Later switches use the installed command:

   ```sh
   sudo darwin-rebuild switch --flake .#COMP-LNY95W42WQ
   ```
