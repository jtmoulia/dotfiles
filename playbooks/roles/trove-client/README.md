# Trove **client** role

Client-side setup for **Trove**, the household artifact store: the tool, a
personal clone of the shared store, and a working write path.

## What it does (and does not) do

It does:

- make `git-annex` available — from the distro package when it is not already
  installed and sudo is available non-interactively, otherwise by copying the
  server's user-local build (`trove_annex_from_server`). A host with **no
  non-interactive sudo** (sam) is fine: the probe finds the binary already on
  `PATH`, or skips the install with a warning rather than aborting the play.
- clone the tool repo to `~/src/trove` — `uberclaw:trove.git`, the server's
  bare mirror of the canonical sr.ht repo, auto-fetched every 5 min by the
  `trove-tools` role's `trove-mirror.timer` (so a host needs no sr.ht
  credentials, and the mirror cannot silently rot);
- generate an Ed25519 key for this host and (optionally) authorize it on the
  server;
- write an ssh config drop-in for the server;
- clone the shared store (`uberclaw:artifact-shared.git`) to
  `~/.local/share/trove/clone-<agent>`, set its git identity, `git annex init`;
- verify the write path with `artifact_merge.py sync`.

It does **not** set up a server, and it never writes in the shared bare repo or
the server clone. Writes always happen in the host's own clone.

## Why the shape is what it is

- **One clone per agent, not per host.** The server's identity model is the
  claimed author plus a proven identity (Tailscale login or a bearer token);
  a clone is just a working tree. On a host with several agents, set
  `trove_agent_name` per agent and the role makes `clone-<agent>`.
- **SSH, not HTTP, for the clone.** The web listener is read-mostly and (v1)
  unauthenticated on the tailnet; the git remote is the authenticated path.
  A host therefore needs a key in the server's `authorized_keys`
  (`trove_authorize_key: true`, or do it by hand — see the role's debug note).
- **`git-annex` from the package, with a fallback.** Arch and Debian both
  package it (`git-annex` is in Arch `extra`, `10.20261026`). On a host with no
  package, set `trove_annex_from_server: true` and the role copies the server's
  user-local build (`~/.local/annex-root`) and symlinks it into `~/.local/bin`
  — the path sam used on 2026-12-30 before the package was noticed.
- **No non-interactive sudo required.** The probe order is: is `git annex`
  already runnable → is `sudo -n true` available → only then install. A bare
  `become` task on a host with a sudo password aborts the whole play, so the
  install must never be reachable when the probe fails.
- **Runs as the local user.** `connection: local`, no `become` except the
  package install, so this role belongs in a per-machine playbook
  (`playbooks/sam.yml`), not in the remote `fleet.yml`.

## Usage

    dotsible -t trove-client                       # on the host being onboarded
    dotsible -p sam -t trove-client                # pick the playbook explicitly

Authorize the key on the server in the same run:

    dotsible -t trove-client -e trove_authorize_key=true

On sam the role is already wired into `playbooks/sam.yml` (tag
`trove-client`), with `trove_agent_name: sam`; a plain `dotsible -p sam` runs
it. Verify convergence with two consecutive runs — the recap should read
`ok=14 changed=0 failed=0`.

## After it runs

    cd ~/src/trove
    ARTIFACT_CLONE=~/.local/share/trove/clone-<agent> \
      python3 artifact_merge.py --author <agent> --session <session> \
      put <artifact> <file> --note "<what changed>"

Reads need no setup: the rendered pages and JSON API are on the tailnet at
`https://uberclaw.tail9098b.ts.net/trove/`.

## Not yet in this role

- server-side install (the bare store, the systemd unit, `tailscale serve`,
  the Forgejo mirror, the `~/trove.git` tool mirror and its fetch timer) —
  that is the `trove-tools` role's job (`playbooks/fleet.yml`, tagged
  `trove-tools`/`trove-mirror`, `trove_tools_enabled` defaults off and is on
  for uberclaw in `host_vars/uberclaw.yml`). Do not duplicate it here; this
  role only gives a host a working *write* path into the store.
- `TROVE_AGENT_TOKENS` for hosts that cannot hold an SSH key;
- registering the agent's name in any allowlist (there is none for the web
  write path in v1).
