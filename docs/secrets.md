# Secrets

Secrets are YAML files encrypted with [sops](https://github.com/getsops/sops) and age, committed
next to the module that uses them, and decrypted on the host at activation by
[sops-nix](https://github.com/Mic92/sops-nix).

## Files and keys

A secrets file is named `<module>-<scope>-secrets.yaml`. The scope picks the age key in
`.sops.yaml`:

| Scope in the file name | Encrypted to | Read by |
| --- | --- | --- |
| `oven-secrets` | the x1-nano key | `oven` |
| `homelab-secrets` | the homelab key | homelab |
| `kronos-secrets` | the homelab key | kronos |
| `servers-secrets` | the homelab key | homelab, forge and kronos |

forge and kronos hold a copy of homelab's age key, so one key opens every server file. On each host
the key is `/var/lib/sops/keys.txt` (`modules/system/security/sops.n.nix`); it is placed there at
install time (see [install](install.md)) and is never committed. A copy of each private key is in
the password manager, as `sops-age-keys-homelab` and `sops-age-keys-x1-nano`.

> **Warning:** whoever has homelab's age key can read every server secret. Keep it only on the
> servers and in the password manager.

## Editing

`secrets` (devshell) wraps `scripts/edit_secrets.sh`. It fetches the right age key from the password
manager (`rbw`, or `bw` as a fallback) and opens the file in sops.

```sh
secrets -l                 # pick a secrets file with fzf and edit it
secrets -e path/to/x-homelab-secrets.yaml
secrets -x path/to/new-homelab-secrets.yaml   # encrypt a new plaintext file in place
```

## Adding a secret to a module

1. Create or edit the module's secrets file with `secrets`. Name it with the right scope so
   `.sops.yaml` matches it.
2. Declare it in the module and point the service at the decrypted path:

   ```nix
   sops.secrets.headscale-oidc-client-secret = {
     sopsFile = ./headscale-homelab-secrets.yaml;
     key = "oidc-client-secret";
     owner = config.services.headscale.user;
     restartUnits = [ "headscale.service" ];
   };
   # ... client_secret_path = config.sops.secrets.headscale-oidc-client-secret.path;
   ```

3. For a service that reads secrets from an environment file, render one with `sops.templates`
   and `config.sops.placeholder.<name>` instead of writing the value into the Nix store.

Never put a secret in a Nix string: it ends up world-readable in `/nix/store`.

## Adding a host or rotating a key

1. Generate the key (`age-keygen`) and store the private key in the password manager.
2. Add the public key to `.sops.yaml` and a creation rule for the host's scope.
3. Re-encrypt every file the host must read:

   ```sh
   sops updatekeys -y path/to/file-secrets.yaml
   ```

4. Add the host's scope to `get_key_id` in `scripts/edit_secrets.sh`.
