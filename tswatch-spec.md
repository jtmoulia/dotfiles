# tswatch — tmux pane state, title, and unread tracking

**Status:** design spec, nothing built yet. Every mechanism marked ✅ was verified on this
machine during design; ⚠️ marks something that still needs a spike.

---

## 1. Goal

One program that owns the tmux window list. For every pane it answers:

| question | states |
|---|---|
| what is running | `idling` · `running` · `waiting` |
| how did it end | `completed` · `failed` |
| have you seen it | `read` · `unread` |

and renders a compact, colored bar. It must work for **shell panes and pi panes alike**,
and must not depend on a tmux plugin or an attached client.

## 2. Hard constraints (all inherited from verified experiments)

1. **`#[...]` color directives inside a user-option *value* do not expand** — they render
   literally. Palette must live in `tmux.conf` format strings. ✅
2. **`#()` does not expand inside `window-status-format`** — no inline shell per window. ✅
3. **`status-interval` is integer-only** — minimum useful value is 1 s. ✅
3b. **Format logic stored in an option VALUE is never expanded** — `#{?…}`, `#{==:…}` and
   `#[…]` inside a `@option` print literally when that option is referenced. Only literal
   text and simple variable references survive. The whole conditional chain must be
   written **literally into `window-status-format`**; `@`-options may hold only plain text
   or a bare glyph reference. ✅
3c. **Nested option NAMES do not resolve** — `#{@tsw_s_#{@tsw_state}}` renders the literal
   string `@tsw_s_working`. ✅ This kills the `@tsw_s_<state>` glyph-table approach.
4. **Animated titles defeat `monitor-activity`** — a pure OSC write sets
   `window_activity_flag` and bumps `window_activity`. Verified twice (the first test was
   invalid: the echoed command line was itself the activity). So the built-in
   unread/activity machinery is **unusable**; unread must be computed from pane content. ✅
5. **`capture-pane` is OSC-blind** — screen hash stable across continuous title writes,
   changes on real output. This is the only reliable output discriminator. ✅
6. **Costs** (per call, measured): `tmux list-windows -a` 2.2 ms · `capture-pane` 2.2 ms ·
   `/proc` tree scan ~1 ms at zero forks · one option write 2.9 ms. A bash prototype at
   10 Hz cost **+1.6 % of one core**.
7. **Batching 3 writes into one `tmux` process: 4.9 ms → 1.7 ms** (3×) ✅.
8. **Control mode removes the cost entirely**: a persistent `tmux -C` connection ran
   **200 commands in 2 ms (0.01 ms each)** with parseable `%begin/%end` replies ✅.
   ⇒ The watcher should hold one control-mode connection, not spawn `tmux` per tick.
9. Window indices are **0-based**; window *names* are not indices. ✅

## 3. Architecture

```
tmux server
 └─ run-shell -b  →  tswatch (single instance, flock-guarded)   ⚠️ verify self-restart
      │
      ├─ one persistent `tmux -C` control connection
      │    ├─ list-windows / list-panes  → pane_pid, current_command, window_active, tty
      │    ├─ capture-pane (per non-active window) → unread
      │    └─ set-option …               → publish state (one write per changed value)
      │
      ├─ /proc walk per pane             → child tree, fg pgroup, per-proc state
      │
      └─ inotify on the per-pane notify files  → shell/pi exit results (event-driven)
```

**Loop shape.** A 100 ms base tick that advances the spinner and re-reads `/proc`.
Cheap work every tick; `capture-pane` on a slower sub-tick (e.g. every 5th tick) for
non-active windows only. Result files arrive by inotify, not polling.

**Single instance.** `flock -n` on `${TMUX_TMPDIR:-/tmp}/tswatch-$UID.lock`. Verified: a
second instance is refused. ✅ Must also handle the `run-shell` respawn-on-reload case ⚠️ —
the lock is re-taken only after the previous holder exits, so the loop should exit on its
own when the tmux server goes away rather than waiting to be killed.

## 4. The nine states, and where each comes from

| state | signal | verified |
|---|---|---|
| `idling` | `tpgid == shell pid` (no foreground process) | ✅ |
| `waiting` | fg proc blocked on the tty: `wchan ∈ {wait_woken, do_epoll_wait}` **and** it holds a pty (`fd/0 → /dev/pts/N`) | ✅ `cat`, `vi` |
| `running` | fg proc sleeping on a timer / doing real work, or child activity | ✅ `sleep`, build loop |
| `completed` / `failed` | **not in the process tree at all** — see §5 | n/a |
| `read` / `unread` | `capture-pane` hash vs. last-focused mark | ✅ |

**Child tracking.** Walk `/proc` from `pane_pid`; pick the foreground group
(`pgid == tpgid`); aggregate. Verified trees: `zsh → node-MainThread`,
`zsh → cat`, and a pipeline collapsing to one foreground group. This gives nuance a
single-pid probe cannot — e.g. a build with N children reports the group, and a shell
sitting behind a *waiting* foreground reader reports `waiting`, not `idling`.

> Caveat: the whole process tree is scanned once per tick regardless of pane count, so
> panes are looked up in the resulting table rather than each triggering its own scan.

### Precedence

```
1. pi-published state  (authoritative if pi is the fg process — shells cannot speak for it)
2. shell-published result, unread, ≤10 s old
3. explicit "waiting" from /proc
4. "running" from /proc (fg proc exists, output seen within last ~2 s)
5. "idling"          (fg proc exists but quiet, or no fg proc)
```

## 5. The hard part: `completed` / `failed`

**There is no ambient signal.** Verified: on process exit the code is consumed by the
parent and vanishes; `/proc/<pid>` is gone once reaped; tmux does not retain it. Even
`agent_settled` in pi carries only `aborted: boolean`, not the full outcome
(`.../core/extensions/types.d.ts:844-848`).

So outcome arrives over an **explicit channel**, always shaped as
`<state>\t<exit-code>\t<epoch-ms>`:

- **shell panes** — zsh `precmd` already has `$?` once per command. One `printf` to a
  per-pane file; no polling, no ambiguity. This is the natural home and it is free.
- **pi panes** — pi publishes its own state and outcome (§6).
- **other TUIs** — unsupported. The watcher reports `running`/`idling` from `/proc` and
  never invents an outcome.

Attempting to infer success from a screen diff would misclassify every build that prints
an error line — rejected.

## 6. pi integration

pi already has everything needed. Confirmed from
`.../core/extensions/types.d.ts`:

- `ExtensionUIContext.setStatus(key, text|undefined)` — `types.d.ts:101`
- `AgentActivityOutcome = "completed" | "aborted" | "error"` — `types.d.ts:795`
- `AgentBeforeSettleEvent extends BoundaryState` (carries `outcome`) — `types.d.ts:836-840`
- `AgentSettledEvent { aborted }` — `types.d.ts:844-848` (**`aborted` only**)
- `UIPromptStartEvent` / `UIPromptEndEvent` (`kind: select|confirm|input|editor|custom`)
  — `types.d.ts:849-862` → **`waiting` knows the prompt kind**, which `/proc` can never
  distinguish.

**Two channels, because pi cannot know its own inner tmux pane id:**

1. `ctx.ui.setTitle("…")` — this is how pi already tags its pane. The watcher parses the
   title it finds on a pi pane and latches that pane → session id.
2. `ctx.ui.setStatus(key, text)` — pi writes structured `@tsw_state` / `@tsw_exit`, the
   watcher copies the latched pane's values onto the right window.

This keeps one writer per tmux option (the watcher), so content and colors never fight.

**Exit status must be published at `agent_before_settle`** — `agent_settled` cannot
distinguish `error` from `completed`. ⚠️ verify `before_settle` fires on the error path
without a retry overwriting the state.

**Known limitation:** two pi sessions in one pane (pi disables its own nesting) are
indistinguishable. Acceptable.

## 7. tmux interface

**Options** (all set by tswatch, or by shells for the result file):

| option | scope | holds |
|---|---|---|
| `@tsw_state` | window | `idling\|running\|waiting\|completed\|failed` |
| `@tsw_unread` | session | space-delimited list of window **indices**, e.g. ` 0 2 ` |
| `@tsw_frame` | session | spinner glyph (fast channel; changes repaint immediately) |

`@tsw_frame` lives at **session** scope so one write repaints every window — the design
goal of "one write, many panes". ✅ `@tsw_state` stays window-scoped: it is low-frequency,
and keying it to the session would need an N-way conditional in the format string.

**Per-window badge from one session option — verified working:** ✅

```
#{?#{m/r:(^| )#{window_index}( |$),#{@tsw_unread}},●,·}
```

A 0-based index list ` 0 2 ` correctly badges windows 0 and 2. (The first draft of this
test was wrong — it listed indices while inspecting windows by *name*.)

Disjointness is guaranteed by construction: the watcher **replaces** a window's own index
on mark-read rather than appending a second entry.

**Glyphs.** `⠋ ⠙ ⠹ …` braille spinner for `running` (10 Hz reads as smooth motion; 5 Hz is
still legible) · `◌` waiting · *(none)* idling · `✓` completed · `✗` failed · `●` unread.
No Unicode codepoint is animated — a font cannot animate, and the emoji that do animate in
some terminals (❤️, 💀) are canvas effects: 1–2 cells, uncontrolled cadence, absent in
Ghostty. Rotating a glyph cycle is as close to a true animation primitive as Unicode gets,
and tmux renders it for free.

**Colors.** Dracula palette: bg `#282a36` · fg `#f8f8f2` · green `#50fa7b` ·
yellow `#f1fa8c` · purple `#bd93f9` · pink `#ff79c6` · cyan `#8be9fd` ·
comment `#6272a4`. (Correcting an earlier claim in this conversation: dracula is from
**2016**, and the bar's current `brightblue`/`brightred`/`brightgreen` are the *oneshot*
palette — present since the original config, not a later layer. Only `status-position top`
is recent, `bfbbd1f`.)

Because of constraint (1), the mapping lives in `tmux.conf`:

```
idling    fg=#6272a4   (comment)   running    fg=#f1fa8c   (yellow)
waiting   fg=#ff79c6   (pink)      completed  fg=#50fa7b   (green)
failed    fg=#ff5555   (red)       unread      fg=#bd93f9  (purple)
```

**VERIFIED FORM** — the conditional chain must be written literally into the format
string (constraints 3b/3c); it cannot be factored into helper options. Confirmed
rendering for all five states, 15–16 visible chars per window:

```
set -g @tsw_frame "⠋"                      # only plain text may live in an option

set -g window-status-format \
  "#I #{?#{==:#{@tsw_state},working},#[fg=#f1fa8c]#{@tsw_frame},}#{?#{==:#{@tsw_state},waiting},#[fg=#ff79c6]◌,}#{?#{==:#{@tsw_state},failed},#[fg=#ff5555]✗,}#{?#{==:#{@tsw_state},completed},#[fg=#50fa7b]✓,}#{?#{m/r:(^| )#{window_index}( |$),#{@tsw_unread}},#[fg=#bd93f9]●,}#{=18:pane_title} "
```

Measured output (styles shown as tmux renders them in `display-message -p`):

| `@tsw_state` | rendered | visible width |
|---|---|---|
| `working` | `#[fg=#f1fa8c]⠋#[fg=#bd93f9]●~/.dotfiles` | 16 |
| `waiting` | `#[fg=#ff79c6]◌#[fg=#bd93f9]●~/.dotfiles` | 16 |
| `failed` | `#[fg=#ff5555]✗#[fg=#bd93f9]●~/.dotfiles` | 16 |
| `completed` | `#[fg=#50fa7b]✓#[fg=#bd93f9]●~/.dotfiles` | 16 |
| `idling` | `#[fg=#bd93f9]●~/.dotfiles` | 15 |

(An `#[…]` that a conditional does *not* emit correctly leaves no style on the text; a
non-matching branch emits nothing at all, not a stray reset.)

The cost of 3b/3c is that this line is verbose and must be kept in sync with the state
set in `@tsw_state`; the benefit is that it is the only form that expands at all.

**zsh's job shrinks** to two lines: an 8-symbol state→glyph map and a
`precmd` that appends `$?` to the per-pane result file. All rendering and color leave zsh.
Even the title could leave zsh — tmux can only set `pane_title` via `select-pane -T`, but
the watcher could write a plain-text `@tsw_title` option (colors from the format, since
option values don't expand styles) and drop the OSC path entirely. ⚠️ needs verification.

## 8. Build & deploy

Recon: there is **no cargo precedent** in `~/.dotfiles` — every `~/.local/bin` entry is a
symlink to a script under `playbooks/roles/<role>/files/`. So a compiled binary is a new
pattern for the role and needs a deliberate choice:

| approach | trade-off |
|---|---|
| **A. cargo build in an isolated container, copy binary in** | simple, but binary is an artifact, not source — can't be rebuilt from the repo without the container recipe |
| **B. `rustup target add x86_64-unknown-linux-musl` + static build** | one self-contained file, no glibc coupling; adds a target install |
| **C. `cargo install --root ~/.local` as a role task** | repo IS the source of truth, rebuilds on change; slow, compiles on every apply |
| **D. source in repo, `cargo build --release` to `~/.local/bin`** | fastest iteration; requires a toolchain at apply time |

**Recommended: B for distribution, D for iteration** — develop with `cargo`, ship a static
musl binary, and keep the source under `playbooks/roles/tmux/files/tswatch/` so the repo
remains the source of truth. Locally, `cargo build --release` finished from a clean cache
in about a second, so no image is needed during iteration.

**Dependencies:** `nix` (inotify), and either `tmux_interface` or a hand-rolled
control-mode client (the protocol is trivial: write a command line, read to `%end`).
Avoid `tmux_interface`'s per-call `Command` spawning — that reintroduces constraint (8).
`libc` for `/proc` reads. Everything else is std.

**docker worktree recipe** (per `~/.pi/agent/AGENTS.md`): clone to
`/tmp/tswatch-work`, edit and `cargo test` inside
`docker run --rm -u $(id -u):$(id -g) -e HOME=/tmp -v /tmp/tswatch-work:/work -w /work
debian:bookworm-slim` (with rust installed, or a `rust:1-slim` image — only
`alpine:latest` and `debian:bookworm-slim` are cached today), then land the diff in the
live tree with `git apply --3way`. Note the live tree currently holds **another session's
staged work** (`playbooks/roles/pi/*`, `cli.yml`, `cog.yml`, `sam.yml`) — never stage or
commit those.

## 9. Verification plan

1. State classifier against a fixed matrix — `/proc` snapshots for `idling` (prompt),
   `running` (`sleep`), `waiting` (`cat`/`vi`), pipeline, nested shell, and a
   shell-behind-a-foreground-reader.
2. Unread against a known OSC writer: hash must stay stable while titles animate, change
   on real output.
3. Mark-read semantics: focus a window → badge clears; unread arrives while focused → no
   badge.
4. Exit status: `true` → `✓`, `false` → `✗`, `sleep 3 && false` → `✗` with the right
   timing; a `✓` after every `ls` must not appear (see open question 2).
5. pi: `error` vs `completed` distinct; `waiting` names the prompt kind.
6. Idempotence: send `run-shell -b` twice; confirm one process and no duplicate writes.
7. Simulated 8-window bar on an 86-col terminal — measure width, confirm no clipping.
8. Cost: measure server CPU with `tmux` in control mode vs. the 1.6 % bash prototype
   baseline; target well under 1 %.

## 10. Open questions

1. **`✓` policy.** A `✓` after every `ls` is noise; a `✗` after a failed build is the one
   you actually want. Options: only for commands running > N seconds (e.g. 5 s); only
   failures; a transient badge for a few seconds; or shown only when the window is
   unread. Needs a decision.
2. **Tick rate.** 10 Hz for a smooth spinner (~1.6 % with spawning; expect a fraction of
   that in control mode) or 5 Hz (still reads as motion)? Braille at 5 Hz is perfectly
   legible.
3. **Shell coverage.** zsh only, or bash too? `bashrc` exists in the repo; bash needs
   `PROMPT_COMMAND` instead of `preexec`/`precmd`.
4. **Nested shells.** The outer shell's `preexec` fires once and no inner hooks exist, so
   the state freezes at `running` for the duration. `/proc` knows the inner shell is at a
   prompt, so the watcher can correct it — name it as the intended behaviour.
5. **`waiting` false positives.** `wchan` is kernel-internal and unstable across versions
   — pairing it with "holds a pty" helps (verified for `cat` and `vi`), but this needs a
   spike on the real workload before it drives a user-visible state.
6. **Who owns `pane_title`?** If the watcher takes titles over via `@tsw_title`,
   `automatic-rename on` and `allow-rename off` become irrelevant and the OSC path can go.

## 11. Phases

0. **Spikes** — resolve §7 caveats (nested option name, conditional styles, `waiting`
   discrimination), and the `agent_before_settle` outcome path. No design commitment
   until these land.
1. **Classifier** — `/proc` walk + control-mode client + state table, driven from a debug
   subcommand that prints its verdict as text. No tmux mutation; testable in isolation.
2. **Renderer** — `@tsw_state` + the `tmux.conf` format; verify colors and width.
3. **Unread** — content hashing on a sub-tick, mark-read on focus.
4. **Outcome** — zsh result file + pi extension publishing `before_settle`.
5. **Deploy** — role task, static binary, `run-shell -b` wiring, cost measurement.
