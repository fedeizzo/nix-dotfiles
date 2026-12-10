{
  flake.modules.nixos.homelab = {
    # Unlocked by the TPM once enrolled (`systemd-cryptenroll --tpm2-device=auto --tpm2-pcrs=7`);
    # otherwise the initrd asks for the passphrase on the console (PiKVM). /data (cryptdata)
    # follows with its keyfile on /persist (disko.n.nix).
    boot.initrd.luks.devices.cryptroot.crypttabExtraOpts = [ "tpm2-device=auto" ];
  };
}
