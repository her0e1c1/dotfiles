#!/usr/bin/env bash

# Usage: claude-plugins.sh install|upgrade|check

set -euo pipefail

# Install pstack with Claude Code's plugin manager so its agents load too and
# `claude plugin update` can track new releases.
# On wsl Claude Code is a mise tool, which a non-interactive shell does not have on PATH.
eval "$(mise -C "$HOME" env -s bash)"

case ${1:-} in
install)
  # Each command is a no-op when the marketplace or plugin is already present.
  claude plugin marketplace add cursor/plugins
  claude plugin install pstack@cursor-plugins --scope user
  ;;
upgrade)
  claude plugin marketplace update cursor-plugins
  claude plugin update pstack@cursor-plugins --scope user
  ;;
check)
  # A disabled plugin is still listed, so check that it is enabled too.
  plugins=$(claude plugin list --json)
  jq -e 'any(.[]; .id == "pstack@cursor-plugins" and .enabled)' <<<"$plugins" >/dev/null
  ;;
*)
  printf 'Usage: claude-plugins.sh install|upgrade|check\n' >&2
  exit 2
  ;;
esac
