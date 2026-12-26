#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Usage: clean.sh [--force]
#   --force  Free disk space even when enough is free

set -uo pipefail

# shellcheck source=lib/repositories.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/repositories.sh"

main() {
  local status=0 dotfiles=~/dotfiles
  local disk_clean=("$dotfiles/scripts/disk-clean.sh" --if-low)
  while [[ $# -gt 0 ]]; do
    case $1 in
    --force) disk_clean=("$dotfiles/scripts/disk-clean.sh") ;;
    *)
      echo "Unknown option: $1" >&2
      return 1
      ;;
    esac
    shift
  done

  operation_in_progress "$dotfiles" ||
    git -C "$dotfiles" stash push --include-untracked -m 'mise run clean' || return

  "$dotfiles/scripts/doctor.sh" --fix || status=$?
  "$dotfiles/scripts/clean-repositories.sh" || status=$?
  "${disk_clean[@]}" || status=$?
  return "$status"
}

# The stash can rewrite this file while it runs. Bash reads a whole line before running it, so exit
# comes from this line and not from the rewritten file.
main "$@"; exit
