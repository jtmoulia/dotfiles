# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

Personal dotfiles repository for jtmoulia. Configurations are organized as Ansible roles and deployed via symlinks to the home directory. The repo targets Arch Linux and macOS (2022 MacBook Pro M1).

## Commands

### Initial Setup

```sh
# Install Python dependencies (requires uv)
uv sync
```

### Deploying Configurations

```sh
# Deploy a specific playbook (playbook name required)
uv run bin/dotsible.sh -p <playbook>

# After first run, a `dotsible` helper is installed to ~/.local/bin:
dotsible -p osx

# Deploy only specific roles via tags
dotsible -p <playbook> -t ssh -t git
```

Vault password files are auto-discovered from `etc/*.password`. The script passes `--ask-become-pass` for privilege escalation.

### Available Playbooks

- `base` — core roles: git, core, zsh, dotsible, tmux
- `cli` — portable CLI config (imports base, adds ssh, emacs)
- `osx` — macOS (imports base, adds emacs, offlineimap, zsh, pass)
- `lenovo-flex-4`, `lenovo-yoga`, `t480` — Arch Linux machine-specific configs
- `agent` — Muse agent VMs (roles: agent-core, agent-wake). Runs from uberclaw against the `agents` inventory group over each VM's reverse SSH tunnel; deploys tooling from the agent-toolkit repo (git.sr.ht:~jtmoulia/gaudi-workspace) rather than carrying copies. Plan: agent-toolkit `config/config-management-plan.md`

## Architecture

### Ansible Structure

All playbooks run against `localhost` with `connection: local`. The inventory is at `playbooks/.inventory`.

Playbooks live in `playbooks/` and compose roles via `import_playbook` (e.g., `osx.yml` imports `base.yml`) and role lists. Playbook-level vars like `dotsible_playbook`, `privileged_package_install`, and `ansible_python_interpreter` control per-environment behavior.

### Roles

Each role under `playbooks/roles/<name>/` follows standard Ansible structure:
- `tasks/main.yml` — installs packages and creates symlinks from `files/` into the home directory
- `files/` — the actual dotfiles/configs (these are what get symlinked)
- `defaults/main.yml` — role variables and feature flags
- `handlers/` — service restart handlers (where applicable)

The deployment pattern is consistent: install a package, then symlink role files into the appropriate home directory location (e.g., `role_path/files/gitconfig` → `~/.gitconfig`, `role_path/files/doom.d/` → `~/.doom.d`).

### Doom Emacs

The Emacs role (`playbooks/roles/emacs/`) manages a Doom Emacs configuration:
- `files/doom.d/init.el` — Doom module declarations
- `files/doom.d/config.el` — main configuration
- `files/doom.d/packages.el` — package declarations
- `files/doom.d/config/` — modular config files split by concern
- `files/doom.d/snippets/` — custom yasnippets

On Linux, Emacs runs as a systemd user service (`emacs.service`). Roles use the `ansible_os_family` fact to conditionally apply Linux-only vs. macOS tasks.

### Key Variables

- `privileged_package_install` — controls `become` for package install tasks (set `false` on macOS where Homebrew doesn't need sudo)
- `local_user` — passed via `--extra` from `dotsible.sh` as `$USER`
- `dotsible_playbook` — records which playbook is active, used by the dotsible helper role
