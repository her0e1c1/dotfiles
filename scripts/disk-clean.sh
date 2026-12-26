#!/bin/bash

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

if [[ $(uname) != Darwin ]]; then
  echo 'Not macOS. Skipped the disk cleanup.'
  exit 0
fi

enough_gib=50
if [[ $if_low == true ]]; then
  available=$(df -g /System/Volumes/Data | awk 'NR == 2 { print $4 }')
  if ((available >= enough_gib)); then
    echo "Skipped the disk cleanup, because $available GiB is free and it starts below $enough_gib GiB."
    exit 0
  fi
fi

rm -rf ~/Library/Caches/go-build || true
if [[ -n $(lsof -t ~/.cache/uv/.lock 2>/dev/null) ]]; then
  echo 'Kept ~/.cache/uv, because uv is running.'
else
  rm -rf ~/.cache/uv || true
fi

claude_tmp=/private/tmp/claude-$(id -u)
for entry in /private/tmp/* "$claude_tmp"/*/* ~/.codex/worktrees/*; do
  [[ -O $entry && $entry != "$claude_tmp" ]] || continue
  active=$(find "$entry" \( -mtime -3 -o -ctime -3 -o -type s \) -print -quit) || continue
  [[ -z $active ]] || continue
  [[ -L $entry ]] || chmod -R u+w "$entry" || true
  rm -rf "$entry" || true
done

if docker info >/dev/null 2>&1; then
  docker system prune --all --force --filter 'label!=com.github.her0e1c1.dotfiles.keep'
  docker volume prune --force
else
  echo 'Docker is not running. Skipped the Docker cleanup.'
fi

df -h /System/Volumes/Data
