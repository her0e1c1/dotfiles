#!/bin/bash

# Free the disk space that coding agents fill up on macOS.

set -euo pipefail

# mise run clean runs this on every target, but the paths below are the macOS ones.
if [[ $(uname) != Darwin ]]; then
  echo 'Not macOS. Skipped the disk cleanup.'
  exit 0
fi

rm -rf ~/Library/Caches/go-build ~/.cache/uv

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
  # Removes stopped containers, unused networks, every image without a container, and the build cache.
  docker system prune --all --force
  # The one-off gcloud containers leave their sign-in and kubeconfig volumes idle between commands.
  docker volume prune --all --force --filter 'label!=com.docker.compose.project=dev-gcp'
else
  echo 'Docker is not running. Skipped the Docker cleanup.'
fi

df -h /System/Volumes/Data
