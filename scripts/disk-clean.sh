#!/bin/bash

# Delete the scratch files and Go build cache that coding agents leave behind, once they have been
# idle for three days. Repository worktrees are left to the apps that made them.
#
# Usage: disk-clean.sh run|dry-run|install|check

set -euo pipefail

IDLE_MINUTES=${DISK_CLEAN_IDLE_MINUTES:-4320}
TMP_ROOT=${DISK_CLEAN_TMP_ROOT:-/private/tmp}
# Every worktree path adds its own entries. Go's own trim waits five days, which is too long here.
GO_CACHE=${DISK_CLEAN_GO_CACHE:-$HOME/Library/Caches/go-build}

LABEL=dotfiles.disk-clean
PLIST=$HOME/Library/LaunchAgents/$LABEL.plist
LOG=$HOME/Library/Logs/dotfiles-disk-clean.log
DOMAIN=gui/$(id -u)

# Print the user's units under TMP_ROOT, NUL separated. A unit is deleted whole or not at all, so a
# checkout never loses only its old files. Claude Code keeps every session below claude-UID, so
# there the unit is one level under each project folder.
tmp_units() {
  local claude_dir
  claude_dir=$TMP_ROOT/claude-$(id -u)
  find "$TMP_ROOT" -mindepth 1 -maxdepth 1 -user "$(id -u)" ! -path "$claude_dir" -print0
  if [[ -d "$claude_dir" ]]; then
    find "$claude_dir" -mindepth 2 -maxdepth 2 -print0
  fi
}

# A unit is idle when nothing in it changed lately and it holds no socket of a running program.
# One that cannot be read in full is kept.
is_idle() {
  local active
  active=$(find "$1" \( -mmin "-$IDLE_MINUTES" -o -cmin "-$IDLE_MINUTES" -o -type s \) -print -quit 2>/dev/null) || return 1
  [[ -z "$active" ]]
}

size_kb() {
  du -sk "$1" 2>/dev/null | awk '{ print $1 }'
}

clean_tmp() {
  local dry_run=$1 unit kb total=0 count=0
  [[ -d "$TMP_ROOT" ]] || return 0
  while IFS= read -r -d '' unit; do
    is_idle "$unit" || continue
    kb=$(size_kb "$unit") || true
    if [[ $dry_run == false ]]; then
      # Go module caches are read only, which stops rm.
      [[ -L "$unit" ]] || chmod -R u+w "$unit" 2>/dev/null || true
      if ! rm -rf -- "$unit"; then
        echo "Could not delete $unit" >&2
        continue
      fi
    fi
    total=$((total + ${kb:-0}))
    count=$((count + 1))
  done < <(tmp_units)
  echo "$TMP_ROOT: $count idle entries, $((total / 1024)) MiB"
}

# Go marks a cache entry as used by updating its mtime, and rebuilds whatever is missing.
clean_go_cache() {
  local dry_run=$1 kb
  [[ -d "$GO_CACHE" ]] || return 0
  kb=$(find "$GO_CACHE" -mindepth 2 -type f ! -mmin "-$IDLE_MINUTES" -print0 |
    xargs -0 stat -f %b 2>/dev/null | awk '{ blocks += $1 } END { print int(blocks / 2) }') || true
  if [[ $dry_run == false ]]; then
    find "$GO_CACHE" -mindepth 2 -type f ! -mmin "-$IDLE_MINUTES" -delete
  fi
  echo "$GO_CACHE: $((kb / 1024)) MiB of idle files"
}

clean() {
  local dry_run=$1
  date '+%F %T'
  [[ $dry_run == false ]] || echo "Dry run: nothing is deleted."
  clean_tmp "$dry_run"
  clean_go_cache "$dry_run"
}

# launchd runs a missed calendar job after the Mac wakes.
plist() {
  cat <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key><string>$LABEL</string>
  <key>ProgramArguments</key>
  <array>
    <string>/bin/bash</string>
    <string>$HOME/dotfiles/scripts/disk-clean.sh</string>
    <string>run</string>
  </array>
  <key>StartCalendarInterval</key>
  <dict><key>Hour</key><integer>12</integer><key>Minute</key><integer>17</integer></dict>
  <key>StandardOutPath</key><string>$LOG</string>
  <key>StandardErrorPath</key><string>$LOG</string>
</dict>
</plist>
PLIST
}

install_agent() {
  mkdir -p "$(dirname "$PLIST")"
  plist >"$PLIST"
  # launchd keeps the old definition until the job is removed.
  launchctl bootout "$DOMAIN/$LABEL" 2>/dev/null || true
  launchctl bootstrap "$DOMAIN" "$PLIST"
}

check_agent() {
  plist | cmp -s - "$PLIST" && launchctl print "$DOMAIN/$LABEL" >/dev/null 2>&1
}

case ${1:-} in
run) clean false ;;
dry-run) clean true ;;
install) install_agent ;;
check) check_agent ;;
*)
  printf 'Usage: disk-clean.sh run|dry-run|install|check\n' >&2
  exit 2
  ;;
esac
