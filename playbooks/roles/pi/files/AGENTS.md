# Working preferences

## Delegation default
- Anything beyond a trivial one-file edit goes to a subagent (`subagent` worker). Stay on the main thread for decisions, integration, and verification of the result.
- Make the subagent task fully self-contained: goal, paths, constraints, how to test, deliverables.

## Container-isolated worktrees (default for repo changes)
- Do code edits in a git clone mounted into a disposable Docker container, not directly in the live working tree.
- Recommended recipe:
  1. `git clone <live-repo> /tmp/<name>-docker-work` and rsync in any uncommitted working-tree files (excluding `.git`, `node_modules`, large data dirs), then commit a `wip: baseline` in the clone so the diff is clean.
  2. `docker run --rm -u $(id -u):$(id -g) -e HOME=/tmp --network none -v <image-specific deps> -v /tmp/<name>-docker-work:/work -w /work node:24-bookworm ...` — edit, test, and commit inside the container.
  3. Back outside: `git -C /tmp/<name>-docker-work diff <baseline>..HEAD | git -C <live-repo> apply --3way` to land the change unstaged in the live tree without committing, leaving pre-existing dirty state intact. Commit in the live repo only when the user asks.
- This avoids conflicts with other sessions working in the same live tree (they may commit meanwhile) and keeps the live repo clean.
- If a live repo has uncommitted work from another session, never stage or commit those files; apply your diff on top and verify `git status` only shows your intended files.
