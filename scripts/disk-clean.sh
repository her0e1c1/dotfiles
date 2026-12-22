#!/bin/bash

# Free the disk space that coding agents fill up on macOS. With --if-low, delete nothing while enough
# space is free, so an hourly run does not download the same images and caches again.
#
# Usage: disk-clean.sh [--if-low]

set -euo pipefail

if_low=false
while [[ $# -gt 0 ]]; do
  case $1 in
  --if-low) if_low=true ;;
  *)
    echo "Unknown option: $1" >&2
    exit 1
    ;;
  esac
  shift
done

# mise run clean runs this on every target, but the paths below are the macOS ones.
if [[ $(uname) != Darwin ]]; then
  echo 'Not macOS. Skipped the disk cleanup.'
  exit 0
fi

enough=50 # GiB
if [[ $if_low == true ]]; then
  available=$(df -g /System/Volumes/Data | awk 'NR == 2 { print $4 }')
  if ((available >= enough)); then
    echo "Skipped the disk cleanup, because $available GiB is free and it starts below $enough GiB."
    exit 0
  fi
fi

# A running go build adds files while rm deletes, which fails rm. That must not stop the rest.
rm -rf ~/Library/Caches/go-build || true
# uvx and uv run execute from the cache, and hold its lock open until they exit.
if [[ -n $(lsof -t ~/.cache/uv/.lock 2>/dev/null) ]]; then
  echo 'Kept ~/.cache/uv, because uv is running.'
else
  rm -rf ~/.cache/uv || true
fi

claude_tmp=/private/tmp/claude-$(id -u)
# Claude Code keeps every session below claude_tmp, so its entries are one level under each project.
# Codex leaves the worktrees it creates behind. The next git worktree prune drops their records.
for entry in /private/tmp/* "$claude_tmp"/*/* ~/.codex/worktrees/*; do
  [[ -O $entry && $entry != "$claude_tmp" ]] || continue
  # Keep anything changed in the last three days, or holding the socket of a running program.
  active=$(find "$entry" \( -mtime -3 -o -ctime -3 -o -type s \) -print -quit) || continue
  [[ -z $active ]] || continue
  # Go module caches are read only, which stops rm.
  [[ -L $entry ]] || chmod -R u+w "$entry" || true
  # One entry that cannot be deleted must not stop the rest.
  rm -rf "$entry" || true
done

if docker info >/dev/null 2>&1; then
  # Removes stopped containers, unused networks, the build cache, and every image without a container.
  # neovim/Dockerfile sets this label on nvim:stable, which has no container between runs.
  docker system prune --all --force --filter 'label!=com.github.her0e1c1.dotfiles.keep'
  # Without --all, this removes anonymous volumes only. The named ones hold data that a stopped
  # project still needs, such as databases, the Neovim undo history, and the gcloud sign-in.
  docker volume prune --force
else
  echo 'Docker is not running. Skipped the Docker cleanup.'
fi

df -h /System/Volumes/Data
