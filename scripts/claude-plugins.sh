#!/usr/bin/env bash

# Usage: claude-plugins.sh install|upgrade

set -euo pipefail

# Install pstack with Claude Code's plugin manager so its agents load too and
# `claude plugin update` can track new releases.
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
*)
  printf 'Usage: claude-plugins.sh install|upgrade\n' >&2
  exit 2
  ;;
esac
