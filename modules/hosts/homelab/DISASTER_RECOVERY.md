# Disaster Recovery Guide

Quick reference for disaster recovery and migration procedures.

---

## Pre-Migration Steps (On Old Homelab)

If migrating to new hardware or recovering from planned maintenance, perform these steps on the **running homelab** before shutdown:

### 1. Create Final Backup

```bash
# Trigger immediate backup (don't wait for scheduled run)
systemctl start restic-backups-backblaze.service

# Wait for completion
systemctl status restic-backups-backblaze.service

# Verify backup succeeded
restic-backblaze snapshots | tail -20
```

### 2. Stop Critical Services (Optional but Recommended)

Ensures consistent state for databases:

```bash
# Stop services that write to databases
systemctl stop immich-server immich-machine-learning
systemctl stop paperless-web paperless-scheduler paperless-task-queue
systemctl stop home-assistant
systemctl stop nextcloud-setup

# Trigger final PostgreSQL dump
systemctl start postgresqlBackup.service
systemctl status postgresqlBackup.service

# Wait a few minutes, then trigger final backup
systemctl start restic-backups-backblaze.service
```

### 3. Backup Media Directories to External SSD

```bash
# Prepare external drive (identify with lsblk)
lsblk

# Mount external drive (example: /dev/sda1)
mkdir -p /mnt/backup_ssd
mount /dev/sda1 /mnt/backup_ssd

# Backup /games (Jellyfin media library + Deluge data)
rsync -avhP --delete /games/ /mnt/backup_ssd/games_backup/

# Backup /home/media (Deluge downloads/cache)
rsync -avhP --delete /home/media/ /mnt/backup_ssd/home_media_backup/

# Verify backup
ls -lh /mnt/backup_ssd/

# Unmount
umount /mnt/backup_ssd
```

### 4. Verify Backup Integrity

```bash
# Check latest snapshot
restic-backblaze snapshots | tail -5

# Verify critical files are in backup
restic-backblaze ls latest | grep -E "acme.json|postgresql|zigbee2mqtt/configuration.yaml"

# Optional: Test restore of small critical file
restic-backblaze restore latest --target /tmp/test-restore \
  --include /persist/var/volumes/traefik/acme.json
ls -lh /tmp/test-restore/persist/var/volumes/traefik/acme.json
rm -rf /tmp/test-restore
```

### 5. Document Current State

```bash
# Export service status
systemctl list-units --state=running > /tmp/running-services.txt

# Export disk usage
df -h > /tmp/disk-usage.txt

# Export network config (if needed for new hardware)
ip addr > /tmp/network-config.txt
```

### 6. Shutdown Safely

```bash
# Final sync
sync

# Shutdown
shutdown -h now
```

---

## Installing and Restoring

After the old system is shut down:

1. Install homelab on the new hardware with nixos-anywhere, following
   [docs/install.md](../../../docs/install.md). Put homelab's sops age key (from Bitwarden,
   `sops-age-keys-homelab`) in `~/homelab-extra/var/lib/sops/keys.txt` so the first boot can decrypt
   the restic credentials. Leave the data disk out (below).
2. After the first boot, stop the services and restore `/persist` from the latest snapshot. The
   backed-up paths are absolute (`/persist/...`), so restore to `/`:

   ```bash
   restic-backblaze restore latest --target /
   ```

3. Reboot, so every service starts from the restored state.
4. Optionally restore `/games` and `/home/media` from the external SSD.

### Secondary data disk (`/data`)

The homelab disko config also declares `disk.data` (Samsung 970 EVO, LUKS `cryptdata`,
keyfile `/persist/etc/luks/data.key`, `destroy = false`). Because of it, `disko-install`
with only `--disk main ...` aborts at eval with `No device passed for disk 'data'`.
Nothing is touched when that happens.

- **Do not** install with the data disk in the config. disko then formats and
  opens that disk too, and it fails without the keyfile on the installer.
- Install with the data disk left out: temporarily drop `disko.devices.disk.data` from
  `modules/hosts/homelab/system/disko.n.nix` (or disconnect the drive).
- After `/persist` is restored (it contains `etc/luks/data.key`), re-add it and deploy.
  `/data` unlocks via `/etc/crypttab` and mounts with `nofail`.
- It holds Loki's logs (`/data/loki`) and the gufo models (`/data/gufo/models`), neither backed up.
  Loki, llama-swap and `gufo-model-sync` stay down until `/data` is mounted. On an empty disk, run
  `systemctl start gufo-model-sync` to download the models again.
- If the keyfile is lost, unlock with the fallback LUKS passphrase from Bitwarden.
- On new hardware with no data disk, keep `disk.data` out of the config entirely.

---

## Post-Restore Issues and Recovery

Quick reference for issues after a restore.

## Pre-Flight Checks

After first boot, verify critical services:

```bash
# Check failed services
systemctl --failed

# Check critical services individually
systemctl status postgresql
systemctl status home-assistant
systemctl status immich-server
systemctl status traefik
```

---

## PostgreSQL Database Corruption

**Symptoms:**

- PostgreSQL fails to start
- Error: `data directory is of wrong version`
- Error: `checksum mismatch` or `page verification failed`

**Recovery:**

```bash
# 1. Check if dumps exist
ls -lh /persist/var/backup/postgresql/

# 2. Stop PostgreSQL
sudo systemctl stop postgresql

# 3. Backup corrupted data (optional)
sudo mv /persist/var/lib/postgresql /persist/var/lib/postgresql.corrupted

# 4. Rebuild as postgres user
sudo -u postgres initdb -D /persist/var/lib/postgresql --data-checksums

# 5. Start PostgreSQL
sudo systemctl start postgresql

# 6. Restore each database from dumps
cd /persist/var/backup/postgresql
for db in nextcloud paperless immich authentik affine; do
  sudo -u postgres createdb $db
  sudo -u postgres pg_restore -d $db ${db}.dump
done

# 7. Restart dependent services
sudo systemctl restart nextcloud-setup
sudo systemctl restart paperless-web
sudo systemctl restart immich-server
```

**If dumps are corrupted:**

- Nextcloud: Files intact, lose shares/calendar/contacts
- Paperless: Documents intact, lose tags/metadata
- Immich: Photos intact, lose albums/faces/metadata
- Authentik: Reconfigure SSO from scratch
- Affine: Workspace data lost

---

## SQLite Database Corruption

### Grafana

**Symptoms:**

- Grafana fails to start
- Error: `database disk image is malformed`

**Recovery:**

```bash
# 1. Try SQLite repair
cd /persist/var/volumes/grafana/data
sqlite3 grafana.db ".recover" | sqlite3 grafana_recovered.db
mv grafana.db grafana.db.corrupted
mv grafana_recovered.db grafana.db

# 2. If repair fails, start fresh
mv grafana.db grafana.db.corrupted
systemctl restart grafana

# 3. Reconfigure
# - Re-add data sources (Prometheus, InfluxDB); Loki is provisioned
# - Re-import dashboards (if not provisioned)
# - Recreate users/org settings
```

### Subtrackr

**Symptoms:**

- Service fails to start
- Error: `database is locked` or `malformed`

**Recovery:**

```bash
# Delete and restart (subscription data lost)
rm /persist/var/lib/subtrackr/subtrackr.db
systemctl restart subtrackr

# Manual re-entry of subscriptions required
```

---

## Home Assistant

**Symptoms:**

- HA fails to start
- Error: `Database malformed` or `cannot open database`

**Recovery:**

```bash
# 1. Check database
cd /persist/var/lib/hass
sqlite3 home-assistant_v2.db "PRAGMA integrity_check;"

# 2. If corrupted, delete history (config survives)
mv home-assistant_v2.db home-assistant_v2.db.corrupted
systemctl restart home-assistant

# 3. Verify
# - Automations intact (YAML config)
# - Device states reload from integrations
# - History lost (regenerates from this point)
```

---

## Zigbee2MQTT Network Key Lost

**Symptoms:**

- Zigbee devices not responding
- `/persist/var/lib/zigbee2mqtt/configuration.yaml` missing or corrupted

**Recovery:**
**CRITICAL**: If network key is lost, ALL devices must be re-paired.

```bash
# Check if configuration exists
cat /persist/var/lib/zigbee2mqtt/configuration.yaml

# If lost, devices are irrecoverable without manual re-pairing:
# 1. Factory reset each Zigbee device (device-specific)
# 2. Zigbee2MQTT will generate new network key
# 3. Pair each device one by one via Z2M UI
```

**Prevention:** The backup includes this file. If restore succeeded, you're safe.

---

## Traefik SSL Certificates Lost

**Symptoms:**

- HTTPS sites show certificate errors
- `/persist/var/volumes/traefik/acme.json` missing or empty

**Recovery:**

```bash
# 1. Check if file exists and has content
ls -lh /persist/var/volumes/traefik/acme.json

# 2. If missing, Traefik will request new certs
# Delete corrupted file
rm /persist/var/volumes/traefik/acme.json

# 3. Restart Traefik (will trigger ACME challenge)
systemctl restart traefik

# 4. Monitor logs
journalctl -u traefik -f

# Certificates will be reissued (may take 5-10 minutes)
# Rate limit: 50 certs/week, so don't do this repeatedly
```

---

## Server Not on the Tailnet (Headscale)

**Symptoms:**

- A server (homelab, forge, kronos) is missing or offline in `headscale nodes list`
- `tailscale status` on the server says `Logged out` / `NeedsLogin`
- Typical after a reinstall, or if `/persist/var/lib/tailscale` was lost

Servers join manually once (no auth key is kept in the repo); the node key is persisted.

**Recovery:**

```bash
# 1. On homelab: delete the old node entry FIRST, otherwise the new node gets a suffixed
#    name (forge-xxxx) and forge.ts.fedeizzo.dev stops resolving
headscale nodes list
headscale nodes delete --identifier <old-id>

# 2. On the server: join, then open the printed URL and log in through Authentik.
#    No --accept-dns flag: servers need MagicDNS (set by the tailscale-server module).
tailscale up --login-server=https://headscale.fedeizzo.dev

# 3. On homelab: tag the new node (homelab needs both tags)
headscale nodes list
headscale nodes tag -i <id> -t tag:server                  # forge, kronos
headscale nodes tag -i <id> -t tag:server,tag:homelab      # homelab

# 4. Check: from homelab, names resolve and backups reach forge
getent hosts forge.ts.fedeizzo.dev kronos.ts.fedeizzo.dev
```

A re-registered node may get a new tailnet IP: update its addresses in
`modules/core/fleet.nix` (`/etc/hosts`, deploy-rs and ssh use those names).

Untagged, a server can't reach or be reached by the other servers: the ACL only allows
`tag:homelab` → `tag:server` and harmonia between `tag:server` nodes.

If homelab itself was reinstalled, restore `/persist/var/lib/headscale` from backup first:
it holds the Headscale database and server keys. Without it every device must log in again.

---

## USB4 H2H Hang at Boot

The `gufo-usb4-h2h` service (gufo's `nixosModules.usb4-rdma`, set up in
`modules/system/hardware/usb4-rdma.n.nix`) sends a message to the
SMU at every boot, about 1 s into stage 2 and before the thunderbolt driver loads, then
resets the USB4 routers. A wrong SMU message can hang the machine.

**Symptom**: homelab stops responding early in boot; the console (KVM) shows nothing new.
The SP5100 watchdog (loaded in the initrd, armed by systemd) resets it after 30 s.

**Recovery**:
1. If it did not reset by itself, power-cycle homelab.
2. The next boot skips H2H by itself: the service finds the marker
   `/persist/var/lib/usb4-h2h/attempt` left by the unfinished attempt. The link then runs at
   about 40-46 Gb/s instead of 65-70.
3. If it still hangs, at the systemd-boot menu press `e` and add
   `systemd.mask=gufo-usb4-h2h.service` to the kernel command line (thunderbolt is then pulled
   in by thunderbolt_ibverbs and typec, without H2H).
4. Once the cause is known (a BIOS update, typically), remove the marker and reboot:
   ```bash
   sudo rm /persist/var/lib/usb4-h2h/attempt
   sudo systemctl reboot
   ```

A BIOS update needs no recovery: the service only runs on the board/BIOS versions in
`hardware.gufo-usb4-rdma.h2h.verifiedBoards` (gufo's defaults list both boards) and logs
"not verified" otherwise. To verify a new version, add it there (the list replaces the
defaults: keep the other board), deploy and reboot: the module sends the SMU's test
message first and stops unless it gets the expected answer. Check `gufo-usb4-status`
afterwards.

H2H is never applied at runtime: on Linux 7.3, unbinding or unloading the USB4 driver while
the peer is connected leaves the peer's XDomain behind, and that cable stays down until a
reboot. Do not unbind, reset or `rmmod` the thunderbolt stack by hand on either host.

## USB4 Cable Down or Slow

`gufo-usb4-status` (read-only) shows each cable's partner, speed and lanes.

- **`STALE XDomain`**: left by an unbind/reset with the peer connected. Reboot this host.
- **`10.0 Gb/s x2`** instead of `20.0 Gb/s x2`: the link trained down (Gen 2). Router
  resets and reboots do not fix it. Unplug that cable and plug it back in.
- **No entry for a cable**: `gufo-usb4-link-kick` on forge resets forge's router once that cable
  has had no link for 4 min (5 min or more after boot), up to 3 times per boot; see
  `journalctl -u gufo-usb4-link-kick` on forge.
  If it stays down, reboot either host, or replug the cable.

## InfluxDB Data Corruption

**Symptoms:**

- InfluxDB fails to start
- Error: `unable to open wal segment` or `snapshot corrupt`

**Recovery:**

```bash
# 1. Check InfluxDB logs
journalctl -u influxdb -n 100

# 2. Try repair
sudo systemctl stop influxdb
cd /persist/var/lib/influxdb
sudo -u influxdb influxd inspect verify-wal

# 3. If repair fails, delete WAL and restart
rm -rf /persist/var/lib/influxdb/wal/*
sudo systemctl start influxdb

# Data loss: Recent metrics (last few minutes to hours)
```

---

## Immich Database Mismatch

**Symptoms:**

- Immich web UI shows errors
- Error: `database schema version mismatch`

**Recovery:**

```bash
# Immich includes auto-migration
# 1. Stop immich services
systemctl stop immich-server immich-machine-learning

# 2. Backup database
sudo -u postgres pg_dump immich > /tmp/immich_backup.sql

# 3. Restart services (will auto-migrate)
systemctl start immich-server immich-machine-learning

# 4. If migration fails, check logs
journalctl -u immich-server -f

# Manual intervention rarely needed
```

---

## Nextcloud Stuck in Maintenance Mode

**Symptoms:**

- Nextcloud shows "Maintenance mode" page
- Database restored but maintenance flag stuck

**Recovery:**

```bash
# Disable maintenance mode
sudo -u nextcloud nextcloud-occ maintenance:mode --off

# Repair if needed
sudo -u nextcloud nextcloud-occ maintenance:repair

# Clear cache
sudo -u nextcloud nextcloud-occ files:scan --all
```

---

## Service-Specific File Permissions

**Symptoms:**

- Service fails to start
- Error: `Permission denied` reading config/database

**Recovery:**

```bash
# PostgreSQL
chown -R postgres:postgres /persist/var/lib/postgresql
chmod 0750 /persist/var/lib/postgresql

# Immich
chown -R immich:immich /persist/var/lib/immich

# Home Assistant
chown -R hass:hass /persist/var/lib/hass

# Zigbee2MQTT
chown -R zigbee2mqtt:zigbee2mqtt /persist/var/lib/zigbee2mqtt

# Media user (Deluge, Jellyfin, etc.)
chown -R 800:1800 /home/media
chown -R media:media /games/jellyfin

# Apply all at once
nixos-rebuild switch
```

---

## Verification Commands

After recovery, verify system health:

```bash
# Check all services
systemctl list-units --failed

# Database connectivity
sudo -u postgres psql -c "SELECT version();"
sudo -u postgres psql -l

# Storage space
df -h /persist /games /home/media

# Recent logs
journalctl -p err -b

# Backup status
systemctl status restic-backups-backblaze.service
```

---

## When to Give Up and Restore from Earlier Backup

If multiple critical services are corrupted:

```bash
# 1. List available snapshots
restic-backblaze snapshots

# 2. Choose an older snapshot
restic-backblaze restore <snapshot-id> --target /persist

# 3. Reboot
reboot
```

---

## Prevention: Regular Testing

```bash
# Monthly: Verify PostgreSQL dumps are valid
pg_restore --list /persist/var/backup/postgresql/nextcloud.dump

# Quarterly: Test restore in VM
# - Restore /persist from backup
# - Boot system
# - Verify all services start

# After major changes: Create manual backup
restic-backblaze backup /persist
```

---

## Emergency Contacts / Resources

- **PostgreSQL recovery**: https://www.postgresql.org/docs/current/backup-dump.html
- **Restic manual restore**: https://restic.readthedocs.io/en/latest/050_restore.html
- **NixOS manual**: https://nixos.org/manual/nixos/stable/

---

**Last Updated**: 2026-02-26
