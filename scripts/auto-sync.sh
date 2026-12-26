#!/bin/bash
# shellcheck source-path=SCRIPTDIR

set -uo pipefail

# shellcheck source=lib/auto-sync-agent.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/auto-sync-agent.sh"

main() {
  local log="$HOME/Library/Logs/dotfiles-auto-sync.log"
  exec >"$log" 2>&1
  date
  PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
  export GIT_TERMINAL_PROMPT=0
  export AUTO_SYNC_JOB=1
  cd ~/dotfiles || return

  local status=0
  mise run clean || status=$?
  mise run sync || status=$?
  if ((status == 0)); then
    rm -f "$AUTO_SYNC_FAILED_LOG"
  else
    cp "$log" "$AUTO_SYNC_FAILED_LOG"
  fi
  return "$status"
}

main "$@"; exit
