# trove-tools role

Deploys Trove (`artifact_merge.py`, private repo
`git@git.sr.ht:~jtmoulia/trove`) and tools-container (dashboard /
path-routing gateway, `git@git.sr.ht:~jtmoulia/tools-container`)
code to a fleet host as systemd **user** services. Code only —
Trove content (`~/artifact-shared.git` + annex, server/writer
clones) is never touched.

## The tool-repo mirror (`~/trove.git`)

Client hosts (see `roles/trove-client`) need the Trove **tool** repo, and
most fleet hosts have no SourceHut key — verified on uberclaw
(Dec 25 2026) and sam (Dec 30 2026): `git ls-remote git@git.sr.ht:...`
from either is `Permission denied (publickey)`.

So this host keeps a bare mirror of sr.ht at `~/trove.git` that keyless
hosts clone over the tailnet, and this role owns its freshness:

- remote `origin` = `{{ trove_tools_mirror_remote }}`
  (`git@git.sr.ht:~jtmoulia/trove`), refspec
  `+refs/heads/*:refs/heads/*` (full mirror, so an upstream force-push
  or a new branch lands too);
- `~/trove/bin/sync-trove-mirror.sh` runs `git fetch --prune origin`;
- `trove-mirror.timer` runs it every `{{ trove_tools_mirror_interval_human }}`
  (plus `{{ trove_tools_mirror_on_boot }}` after boot).

The mirror tasks are tagged `trove-mirror`, so they can be run on their
own: `dotsible -p fleet -t trove-mirror`.

The remote is **asserted, not added blind**: if `~/trove.git` exists
with a different `origin`, or any extra remote, the run fails instead of
repointing it. The bare repo itself is created out of band (a one-off,
not per-deploy); if it is absent the mirror tasks skip.

### Why this exists (Dec 30 2026)

The mirror was found stuck at `main` = `7f60e7e` while sr.ht was 2
commits ahead (`91bdf63`, `f1737c6`), because it had **no remote at
all** and nothing fetched it. sam had cloned its tool from it and was
running 2-commits-stale code; a plain `git fetch` in sam's clone found
nothing, because the mirror never fetched. The deployed
`artifact_merge.py` on uberclaw (`da11d08b`) matched sr.ht, so the
*deployment* was fine — it was the mirror that had rotted. The fix
(remote + timer) was first hand-installed on uberclaw, then moved here.

## Deploy / update from any machine

Prereqs on the control machine: tailnet access to the host, an SSH
key the host accepts for `jtmoulia`, an SSH key `git.sr.ht`
accepts (both repos are private), `rsync`, and this dotfiles
checkout (`uv sync` once). The host needs only `python3`, `rsync`,
and user linger — by default (`trove_tools_clone_via: control`)
pinned checkouts are staged on the control machine
(`~/.cache/trove-tools-deploy/`) and rsynced over, because
uberclaw has no SourceHut key. Set `trove_tools_clone_via: host`
to clone on the host instead once it has one (e.g. read-only
deploy keys on both repos).

```sh
# 1. Drift report first (read-only; health GETs are the only requests)
dotsible -p fleet --limit uberclaw -t trove-tools --check --diff \
  -e trove_tools_enabled=true

# 2. Apply (clone/pull pinned commits, units, restart on change,
#    serve-route assert, health GETs expecting 200)
dotsible -p fleet --limit uberclaw -t trove-tools \
  -e trove_tools_enabled=true
```

Once `trove_tools_enabled: true` is set in
`playbooks/host_vars/uberclaw.yml`, the `-e` override is unnecessary
and a plain fleet run includes the deploy. It ships `false` so the
first real run is a deliberate act after reviewing check-mode diff.

Units are user-scope, checkouts in `~/src/`; become only for caddy install/config (443 front door).
(dotsible still passes `--ask-become-pass`; nothing here uses it.)

## Updating / rollback

Versions are pinned commits in `defaults/main.yml`
(`trove_version`, `tools_container_version`). To update: bump the
pin, check-mode, apply. Rollback is the same with the previous pin.
A dirty checkout on the host fails the run (`force: false`) instead
of being overwritten — resolve by hand, then re-run.

First apply migrates the units from the old unversioned copy dirs
(`~/artifact-merge`, `~/tools-container`) to git checkouts in
`~/src/trove` and `~/src/tools-container`. The old dirs are left in
place as fallback; delete them manually once the new layout has
run clean for a while.

## Tailscale Serve / 443 front door

443 is Tailscale Funnel -> Caddy on 127.0.0.1:8775 (this role
installs caddy + /etc/caddy/Caddyfile). Tailscale terminates TLS;
public Funnel requests carry `Tailscale-Funnel-Request: ?1`
(tailscaled-set, unspoofable) and Caddy only lets them reach
`/s/*` (share listener). All other paths are tailnet-only and
404 publicly. Tailnet routing: `/s/*` share listener,
`/oauth|/openclaw` OpenClaw, everything else tools-container.

Never re-add per-path 443 serve handlers: they would bypass the
front door. Default is assert-only (funnel root -> 8775 present);
`trove_tools_manage_serve: true` ensures the funnel root.
Rollback: `tailscale funnel --https=443 off`, re-add the old
per-path serve handlers to 8772/18789, share links back to
:10000 (funnel /s there kept as fallback).
