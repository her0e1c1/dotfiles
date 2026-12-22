#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# The hourly job of the launchd agent that AUTO_SYNC=1 installs. mise run clean stashes the
# changes that tools write into ~/dotfiles and the REPOSITORIES clones, so the pulls in mise run sync
# can fast-forward. Without --force it cleans the disk only when space is low. Each run replaces the
# log of the one before. A failed run also copies its log to $AUTO_SYNC_FAILED_LOG, which doctor.sh
# reports until a run succeeds.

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
  # A problem that clean leaves, such as a cask that needs sudo, must not stop the pull.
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
