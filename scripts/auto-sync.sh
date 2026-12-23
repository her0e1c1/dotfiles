#!/bin/bash

# The hourly job of the launchd agent that AUTO_SYNC=1 installs. mise run clean stashes the
# changes that tools write into ~/dotfiles and the REPOSITORIES clones, so the pulls in mise run sync
# can fast-forward. Without --force it cleans the disk only when space is low. Each run replaces the
# log of the one before.

set -uo pipefail

main() {
  exec >"$HOME/Library/Logs/dotfiles-auto-sync.log" 2>&1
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
  return "$status"
}

# The stash in mise run clean can rewrite this file while it runs. Bash reads a whole line before
# running it, so exit comes from this line and not from the rewritten file.
main "$@"; exit
