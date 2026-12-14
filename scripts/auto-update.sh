#!/bin/bash

# The hourly job of the launchd agent that AUTO_UPDATE=on installs. mise run clean discards the
# changes that tools write into ~/dotfiles, so the pull in mise run update can fast-forward. Each run
# replaces the log of the one before.

set -uo pipefail

main() {
  exec >"$HOME/Library/Logs/dotfiles-auto-update.log" 2>&1
  date
  # launchd starts jobs with a PATH that lacks Homebrew, where mise lives.
  PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
  # Fail instead of waiting for a username or a sudo password that nobody can type.
  export GIT_TERMINAL_PROMPT=0
  cd ~/dotfiles || return

  local status=0
  # A problem that clean leaves, such as a cask that needs sudo, must not stop the pull.
  mise run clean || status=$?
  mise run update || status=$?
  return "$status"
}

# The reset in mise run clean can rewrite this file while it runs. Bash reads a whole line before
# running it, so exit comes from this line and not from the rewritten file.
main "$@"; exit
