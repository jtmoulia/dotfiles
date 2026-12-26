#!/usr/bin/env bash
# hub-dotsible.sh — run the uberclaw playbook from cog, over ssh.
#
# Unlike `dotsible` (which targets localhost via playbooks/.inventory), the hub
# lives on another machine and the only allowed direction is cog -> uberclaw.
# Uberclaw must never gain a route back to personal machines, so we push to it
# rather than running ansible on it.
#
# Usage:
#   uv run bin/hub-dotsible.sh                 # check + apply
#   uv run bin/hub-dotsible.sh --check         # dry run
#   uv run bin/hub-dotsible.sh -- -t hubdeploy # extra ansible args after --
set -euo pipefail

script_path="$(readlink -f "${BASH_SOURCE[0]}")"
dotfiles_path="$(cd "$(dirname "$(dirname "${script_path}")")" && pwd)"

host=${HUB_HOST:-uberclaw}

# `--` separates our args from passthrough ansible args (mirrors bin/dotsible.sh).
check=
extra=()
while [ "$#" -gt 0 ]; do
    case "$1" in
        --check) check="--check"; shift ;;
        --) shift; extra=("$@"); break ;;
        *) echo "Unexpected argument: $1" >&2; exit 1 ;;
    esac
done

# Ask for the become password because the playbook installs packages (sudo).
ANSIBLE_COW_SELECTION=random ansible-playbook \
    --inventory "${host}," \
    --ask-become-pass \
    $check \
    "${dotfiles_path}/playbooks/uberclaw.yml" \
    --extra "local_user=$USER" \
    "${extra[@]}"
