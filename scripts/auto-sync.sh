#!/bin/bash
# shellcheck source-path=SCRIPTDIR

set -uo pipefail

# shellcheck source=lib/auto-sync-agent.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/auto-sync-agent.sh"

main() {
  local log="$HOME/Library/Logs/dotfiles-auto-sync.log"
  exec >"$log" 2>&1
  date
  # launchd starts jobs with a PATH that lacks Homebrew, where mise lives.
  PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
  # Fail instead of waiting for a username or a sudo password that nobody can type.
  export GIT_TERMINAL_PROMPT=0
  # Tells the auto-sync step that it runs in this job, so that it does not unload it. launchd names
  # the job in XPC_SERVICE_NAME, but child processes read 0 there.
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

# The stash in mise run clean can rewrite this file while it runs. Bash reads a whole line before
# running it, so exit comes from this line and not from the rewritten file.
main "$@"; exit
