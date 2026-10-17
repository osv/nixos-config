---
name: kopia-backup
description: Kopia backup troubleshooting and routine operation (snapshots, sync, repository password/keyring, rclone gdrive backend, web UI). Use for any problem or question involving kopia or kopia backup.
---

# Kopia Backup Guide

Troubleshooting and routine operation for the kopia backup setup managed by
this NixOS configuration. Full manual: `modules/nixos/opt/apps/kopia/README.md`.

## Operating constraints (CRITICAL — read first)

These rules override everything else in this skill:

1. **Diagnostics only by default.** Run read-only commands (see Diagnostics
   below) to understand the situation. Nothing else without asking.
2. **Never change, delete, or create anything in the backup system without
   explicit user confirmation** — no `kopia snapshot create`, no
   `kopia maintenance run`, no `kopia repository disconnect/repair`, no
   deleting files, no restarts of services. Recommend the command, explain
   why, and let the user decide and run it (or explicitly approve it first).
3. **Never read the repository password from the password manager.** Do not
   run `pass show` (or `pass show -c`) for any kopia-related entry, do not
   read keyring dumps, do not ask the user to paste the password into the
   chat. When the password is needed, give the user the exact command to run
   manually in their own terminal (e.g. for `connect from-config`).
4. **Password-entering commands are always run by the user**, in a real
   terminal, never by Claude — the prompt must not leak into logs or
   transcripts.

## Diagnostics — run these first

Run these read-only commands before advising anything:

```bash
kopia repository status    # repo opens without a password prompt = keyring OK
kopia snapshot list        # sources and how stale the newest snapshot is
kopia maintenance info     # maintenance schedule and owner
pass ls | grep -i kopia    # manual pass entries (OAuth client, master password)
busctl --user list | grep -i secrets   # pass-secret-service must own org.freedesktop.secrets
```

## Architecture

```
kopia → rclone remote "gdrive" → Google Drive kopia/shared
```

- Repository: rclone backend, remote path `gdrive:kopia/shared`, config at
  `~/.config/kopia/repository.config`.
- Snapshot sources (per `user@hostname:/path`): `~/Documents`, `~/work/kayzen`,
  `~/work/other/kayzen`. Check actual sources with `kopia snapshot list` —
  they differ per host.
- Maintenance owner: `krypton`. Full maintenance runs only there.
- Retention (global policy): 10 latest / 7 daily / 4 weekly / 12 monthly / 48 hourly.
- Snapshots are **manual by design** — there is no timer. If the newest
  snapshot is weeks old, that is expected; offer to create one.
- OAuth token for rclone lives in `~/.config/rclone/rclone.conf` (persisted,
  mode 0700, never committed or copied).

## Password handling (critical)

The repository password must **never** exist in plaintext anywhere:

- No `--password` flag, no `KOPIA_PASSWORD` env var, no unprotected fallback
  file `~/.config/kopia/repository.config.kopia-password`.
- The only sanctioned storage is the OS keyring: the module sets
  `KOPIA_USE_KEYRING=true` globally, kopia talks to `org.freedesktop.secrets`
  (provided by `pass-secret-service`), which is backed by the user's
  GPG-encrypted `pass` store.
- Master copy of the password lives in pass at `backup/kopia-google-drive`.
  Only the **user** may reveal it, manually in their terminal:
  `pass show -c backup/kopia-google-drive` (clipboard, 45s). Claude must
  never execute this or read the result.
- Password resolution order: `KOPIA_PASSWORD` env → keyring → terminal prompt.
  The env var is forbidden by policy; the keyring must be the working path.
- Health check: `kopia repository status` must open the repository **without
  asking for a password**. If it prompts or errors, see problems below.

## Routine operation — what to recommend and why

These are the commands to **recommend to the user** (see Operating
constraints — do not execute them unasked):

```bash
# Create snapshots (the "sync"). Run per source; --all covers every source:
kopia snapshot create ~/Documents
kopia snapshot create ~/work/kayzen
# or: kopia snapshot create --all

kopia snapshot list          # verify snapshots landed, check age
kopia repository status      # repo reachable, password chain works
kopia maintenance info       # next maintenance window
```

- `kopia maintenance run --full` — **only on `krypton`** (maintenance owner).
  Other hosts must not run it concurrently.
- Periodically test-restore a small snapshot into a separate directory
  (see Restore in the README) — do not wait for an emergency.

## Estimating size before the first snapshot of a new source

Do this BEFORE the first `snapshot create`: the first snapshot defines what
gets uploaded, and undoing a bad first snapshot requires `snapshot delete`
plus maintenance to reclaim space.

Order matters:

1. **Policy first, estimate second.** `kopia snapshot estimate` takes no
   ignore flags — it applies the source policy. Without a policy it counts
   everything. So: `kopia policy set <path> --add-ignore 'rule' ...` (repeat
   the flag per rule; quote globs like `'.direnv*'`), confirm with
   `kopia policy show`, then estimate. Policy set is a repository change —
   user confirmation required (see Operating constraints).
2. `kopia snapshot estimate <path>` is **read-only** (no blobs, no snapshot
   entry). On kopia 0.23.1 it prints logical sizes per size-bucket only — no
   dedup split, and "upload time" assumes the full size.
3. Cross-check raw sizes with find/du mirroring the ignore patterns, e.g.:
   ```bash
   find <path> \( -type d \( -name node_modules -o -name .angular ... \) -prune \) \
     -o -type f -printf '%s\n' | awk '{s+=$1} END {print s}'
   ```
   Ignore rules without a slash match basenames at any depth (gitignore-like).
   For dedup potential, check whether the big files already exist in another
   snapshotted tree (e.g. is the same `.git` pack present in the old checkout?).
4. Compression reality: already-compressed data does not shrink —
   `.git/objects/pack/*.pack` (zlib inside), archives, media. A 430 MB pack
   costs ~430 MB in the repo regardless of zstd. Source code reaches ~3–5x
   with the global zstd-better-compression. Rough forecast:
   `incompressible_raw + compressible_raw / 3`.
5. Measure the actual footprint: capture `kopia blob stats` before and after
   the snapshot; the delta is the real repo growth. Note `blob stats` lists
   every blob over rclone — takes minutes; run in background or with a long
   timeout.

## Monitoring a running `snapshot create`

Console output is buffered when piped (non-TTY) — read the DEBUG log
instead: `~/.cache/kopia/cli-logs/kopia-*-snapshot-create.*.log` (aliased by
`latest.log` while it runs).

- Reading phase: `/proc/<kopia-pid>/io` `read_bytes` vs known source size.
- Upload phase: `grep PutBlob <log> | tail` — pack uploads are ~20 MB blobs;
  sum `"length":` fields with awk for uploaded bytes so far.
- Successful-end signature: epoch/index activity (`PutBlob` of `xn0_*` /
  `xw*` blobs, `ListBlobs` of `xn`/`xw` prefixes), then **`DeleteBlob` of the
  process's own session blob** (its `-s...` suffix matches the session in
  every pack blobID). The snapshot appears in `kopia snapshot list` only
  after that — a UI will not show it earlier either.
- Google Drive throttles after bulk uploads: expect 7–9 s for tiny ops and
  silent gaps of 10–25 minutes with zero log lines (rclone retries
  internally). Do not kill the process over a gap; on a big first upload the
  tail phase can take tens of minutes. Only a gap of ~30+ minutes with no
  log activity at all justifies killing and re-running — it is safe, dedup
  reuses uploaded chunks and the retry uploads only the remainder.

## Common problems → fixes

### `Enter password to open repository: ... inappropriate ioctl for device` loop

The keyring has no kopia entry, so kopia falls back to a terminal prompt that
cannot work without a TTY (background server, scripted run).

Fix — **the user runs this in a real terminal** (it asks for the password
once, then stores it in the keyring because `KOPIA_USE_KEYRING=true` is set
globally; the prompt must not pass through Claude's tools or logs):

```bash
kopia repository connect from-config --file ~/.config/kopia/repository.config
kopia repository status   # verify: no prompt anymore
```

### Unprotected fallback password file

```bash
test ! -e ~/.config/kopia/repository.config.kopia-password && echo OK
```

If it exists: fix `pass-secret-service` first (see below), then have the
**user** delete the fallback file and reconnect as above so the password
lands in the keyring. Never delete the fallback file yourself.

### `org.freedesktop.secrets` missing from `busctl --user list`

pass-secret-service is down, so the keyring is unreachable and kopia cannot
read the password. Propose restarting the user service or relogging (ask
before doing it):

```bash
systemctl --user restart pass-secret-service
```

### kopia-ui (Electron) window never opens

kopia-ui requires a system tray: without one, its Electron main process hangs
forever on `new Tray()` and never creates a window; GTK accel-group errors in
the log are harmless noise. The tray is the polybar `tray` module
(`modules/nixos/opt/desktop/xmonad/polybar/config/temp-polybar.ini`).

Preferred alternative: the `kopia-web` command from `packages/kopia-web/` —
launches `kopia server --ui` on `https://127.0.0.1:51515` and opens the
browser. Notes:

- The script passes `--async-repo-connect` (required, otherwise the server
  dies when it cannot prompt for the repo password at startup).
- Basic-auth login/password are printed at launch; the browser URL embeds
  them (Firefox autologs in).
- The self-signed certificate is stable (fixed port + persistent cert in
  `~/.cache/kopia-web`) — accept the browser exception once, forever.

### Snapshot/policy from CLI not visible in kopia-web UI

`kopia server --ui` (kopia-web) is a separate process with its own cached
view of sources; snapshots created by CLI processes appear only after its
refresh cycle (epoch refresh runs ~every 20 min). Check the server log's
last-write time — `ls -lat ~/.cache/kopia/cli-logs/*server-start*` — entries
created after that moment (verify with `kopia snapshot list`) are invisible
to the UI until it re-syncs.

Fix, in order: hard-reload the page (Ctrl+Shift+R) → wait a refresh cycle →
restart kopia-web (user runs it; also the reliable fix):

```bash
pkill -f 'kopia server start --ui' && sleep 2 && kopia-web
```

A policy created before the server's last sync shows up while a newer
snapshot does not — that mismatch means the stale-cache case, not data loss.

### rclone / Google Drive failures

```bash
rclone lsd gdrive:kopia    # must list the kopia directory
```

If this fails: OAuth token expired or the remote config is broken. Re-run
`rclone config` on the affected host using the personal OAuth Client ID and
secret with the `drive.file` scope (see README for the full procedure). Each
workstation authorizes separately; use the same OAuth client everywhere.

## Safety rules

- **Never** store or pass the repository password in plaintext — no
  `--password`, no `KOPIA_PASSWORD`, no fallback files. `KOPIA_USE_KEYRING`
  is the mechanism that keeps it GPG-encrypted in pass.
- **Never** run `rclone sync`/`move`/`delete` against `gdrive:kopia/shared` —
  kopia must manage repository files itself. Do not modify that directory.
- **Never** copy or commit `~/.config/rclone/rclone.conf`.
- Restore into a separate directory first; verify data before overwriting
  anything.

## References

- Full ops manual: `modules/nixos/opt/apps/kopia/README.md` (initial setup,
  restore procedure, adding workstations, disaster recovery)
- NixOS module: `modules/nixos/opt/apps/kopia/default.nix`
- Browser UI package: `packages/kopia-web/default.nix`
