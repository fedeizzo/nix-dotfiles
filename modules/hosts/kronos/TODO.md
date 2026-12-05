# kronos — TODO

- [ ] Shared ROCm cache: `rocmSupport = true` makes every Strix Halo host (homelab, forge, kronos)
  rebuild the same ROCm closure (448 derivations on the kronos install). Serve one host's store to
  the others (`harmonia`, or a private cachix) and add it to `substituters` in
  `modules/system/nix/nix.n.nix` and to the installer step in `README.md`.
  See README "Notes on binary caches" and `modules/hosts/forge/forge-ideas.md` §3.
- [ ] Add kronos to nix-topology (`modules/system/nix/flake/topology.nix`).
- [ ] README: mention kronos next to the forge-only examples in "Remote installation with
  nixos-anywhere" (sops key note, `eno1` interface note; kronos is on Wi-Fi `wlp99s0`).
