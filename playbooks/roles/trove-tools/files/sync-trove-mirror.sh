#!/bin/sh
# Keep the bare mirror ~/trove.git current with sr.ht (the canonical
# Trove tool repo). Client hosts without a SourceHut key clone
# uberclaw:trove.git over the tailnet, so this mirror must not go
# stale.
#
# Installed by the trove-tools role (trove-mirror.{service,timer}).
# Hand-installed on uberclaw 2026-12-30 after the mirror was found
# stuck at 7f60e7e while sr.ht was 2 commits ahead (91bdf63,
# f1737c6); this file is that fix, moved into Ansible.
set -eu
git -C "$HOME/trove.git" fetch --prune --quiet origin
