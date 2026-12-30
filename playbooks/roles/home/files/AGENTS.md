# This machine (Thomas's home directory)

How the filesystem is laid out and where things belong. This file is about
*where things live*, not how to work — the always-loaded working conventions
live in `~/.pi/agent/AGENTS.md`. Scope: this file applies to any session
started anywhere under `$HOME`. A nested `AGENTS.md` in a project repo adds
project rules on top; it does not replace this one.

The host tells you what to expect. Check `hostname` first:

| Host | Shape |
|---|---|
| `cog`, `sam` | Arch/KDE desktops, Wayland, full GUI |
| `hab` | headless Arch server — no GUI, no keychain, no autostart |
| macOS | `osx.yml` playbook; the XDG section below does not apply |

## Where source lives

**`~/src` is the home for source code.** One directory per repo, cloned
directly (`~/src/<repo>`), never machine-specific copies with suffixes.

`~/src` also holds agent tooling that is *not* part of this dotfiles repo:

| Path | What it is |
|---|---|
| `~/src/hog-agent-skills` | personal agent skills, `themes/`, and shared `scripts/` |
| `~/src/swarm-skills` | agent-messaging skills |
| `~/src/mypi` | local-only pi packages |
| `~/src/hogmacs` | the literate Emacs config (`README.org` is the source; `init.el`/`lisp/` are generated) |

Local-only checkouts have **no remote configured** — they cannot be cloned from
anywhere else, so never "restore" them by recreating the directory.

Existing sprawl is documented, not blessed: `~/Projects`, `~/data`, `~/lib`,
`~/exe`, `~/go`, `~/openclaw*` and similar predate this rule. Put **new** work
in `~/src`; leave the old ones where they are unless you are deliberately
migrating them.

## XDG directories (Linux)

Use the XDG base directories rather than inventing a new dotdir at `$HOME`:

| Variable | Default here | Use for |
|---|---|---|
| `$XDG_CONFIG_HOME` | `~/.config` | config files (one dir per app) |
| `$XDG_DATA_HOME` | `~/.local/share` | app data, installed data files |
| `$XDG_STATE_HOME` | `~/.local/state` | logs, history, last-state |
| `$XDG_CACHE_HOME` | `~/.cache` | regenerable caches |
| `$XDG_BIN_HOME` | `~/.local/bin` | user executables (`executable` perms) |

None of these are set as environment variables on this machine, and nothing
needs to be: every program defaults to the paths above, and `~/.local/bin` is
already on `PATH`. So **write to the path, do not set the variable** — and if
you do set an XDG variable for a tool at runtime, set it to the default above
or you have moved that tool's state off the beaten path for no reason.

Rules that follow from this:

- A new tool's config goes in `~/.config/<tool>/`, its cache in
  `~/.cache/<tool>/`, its binary in `~/.local/bin/`. Never a bare
  `~/.<tool>rc` or a new `~/.<tool>/` for cache-or-config-shaped data.
- When a tool's own default disagrees with XDG, point it at the XDG path with
  its documented env var (`XDG_*`, or the tool's own, e.g. the `*_HOME`
  family) — do not create a symlink from the XDG path to the tool's dotdir.
- `~/.local/share` and `~/.cache` are per-user and machine-local. They are
  **never** synced, backed up as configuration, or committed.

## Which directories may grow, and where they go

| Growth | Where | Notes |
|---|---|---|
| Big downloads, build trees, archives | `~/tmp` or `/tmp` | not in `~/src`, not in `~/Downloads` |
| Things you *can* re-download | `~/.cache/<tool>/` | deleting them must always be safe |
| Synced shared material | `~/Sync/` (`org`, `samples`, `Wallpapers`, …) | Syncthing; present on desktops, may be absent on servers — treat as optional |
| Backups | `~/backups/` | machine-local snapshots |

`~/Downloads` is for things you are still actively dealing with. Once a
download is used, move it to its home directory or delete it — do not let it
become a permanent archive.

## Containers

When working in a container, mount only what the task needs. Prefer mounting
the **specific project** at the same path (`-v ~/src/foo:/src/foo`) over
mounting `$HOME`, which exposes credentials, keys and agent config.

If a container needs the toolchain rather than just the code, nest the tree:

```bash
docker run --rm -it \
  -v ~/src:/src -v ~/.cache:/home/me/.cache \
  -w /src/foo my-image
```

Inside the container, follow the same XDG rules above — the mounted
`~/.cache` makes them work unchanged. Never mount `~/.pi/agent` or
`~/.claude` into a container you do not trust: both contain credentials.

## Working conventions that apply here

When working in a git repo, commit logical changes as you go rather than
accumulating many unrelated changes. Each commit is a coherent unit of work
(a bug fix, a feature, a refactor), and it says *why* in the message.

Never stage or commit work you did not create. Several agent sessions share
this home directory, and the repos under `~/src` — especially `~/.dotfiles` —
often hold another session's uncommitted files. Leave them uncommitted, apply
your change on top, and check `git status` shows only your intended paths.

## Do not hand-edit these

Some files in this home directory are generated or linked from
`~/.dotfiles`. Editing them on the machine looks like it worked and is
reverted by the next `dotsible` run:

- `~/AGENTS.md`, `~/CLAUDE.md` — symlinks to `playbooks/roles/home/files/`
- `~/.claude/CLAUDE.md`, `~/.claude/settings.json`, `~/.claude/statusline.sh`
- `~/.pi/agent/AGENTS.md`, `~/.pi/agent/themes/*`

Change the file under `~/.dotfiles/playbooks/roles/<role>/files/`, then apply
the role (`dotsible -t <role>`). Otherwise the change is invisible to every
other machine and will be lost.

`~/.dotfiles` is frequently mid-edit by another agent session. Do not run
`git add -A` there, do not commit files you did not create, and do not "tidy"
its dirty state.
