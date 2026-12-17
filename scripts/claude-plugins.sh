#!/usr/bin/env bash

# Usage: claude-plugins.sh install|upgrade|check

set -euo pipefail

# Install pstack with Claude Code's plugin manager so its agents load too and
# `claude plugin update` can track new releases.
# wsl does not install Claude Code, so skip a machine without it.
if ! command -v claude >/dev/null; then
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
  exit 0
fi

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
