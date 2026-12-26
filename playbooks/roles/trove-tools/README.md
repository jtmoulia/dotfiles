# trove-tools role

Deploys Trove (`artifact_merge.py`, private repo
`git@git.sr.ht:~jtmoulia/trove`) and tools-container (dashboard /
path-routing gateway, `git@git.sr.ht:~jtmoulia/tools-container`)
code to a fleet host as systemd **user** services. Code only —
Trove content (`~/artifact-shared.git` + annex, server/writer
clones) is never touched.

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

No sudo/become: units are user-scope, checkouts are in `~/src/`.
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

## Tailscale Serve

Default is assert-only: the role reads `tailscale serve status`,
asserts `/trove` and `/tools` route to tools-container, and
health-GETs the tailnet URLs. It does not rewrite serve config,
because the live table carries routes this role does not own
(openclaw, briefing, matrix, legacy per-port entries).
`trove_tools_manage_serve: true` additionally ensures the two
paths additively (`tailscale serve --bg --set-path ...`); it still
never removes or rewrites other routes. No Funnel, ever.
