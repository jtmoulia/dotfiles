# hubdeploy role

Host half of the hub **super-deploy**. The source→service inventory and the
deploy *driver* live in the private `hubops` repo; this role only prepares a
machine to be a good, inspectable deploy **target**.

## What it does

1. Installs the packages the push-deploy primitive needs (`rsync`, `git`,
   `python3`, `curl`).
2. Creates `~/.local/state/hubdeploy`.
3. Installs `~/.local/bin/hub-health`, a read-only probe of the hub's loopback
   services (name → port/path in `defaults/main.yml`), and runs it once so the
   play output shows the actual state.

It deliberately ships **no code and no secrets** — it is safe in the public
dotfiles repo.

## Usage

Run it from cog, over ssh, against the hub (the only allowed direction;
uberclaw never gets a route back to personal machines):

    uv run bin/hub-dotsible.sh            # apply
    uv run bin/hub-dotsible.sh --check    # dry run (still probes health)

Adopt a new loopback service by adding it to `hubdeploy_services` in
`defaults/main.yml` and to the `SERVICES` array in `files/hub-health.sh`.
