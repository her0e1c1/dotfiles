#!/usr/bin/env bash

set -euo pipefail

if ! command -v claude >/dev/null; then
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
  exit 0
fi

case ${1:-} in
install)
  claude plugin marketplace add cursor/plugins
  claude plugin install pstack@cursor-plugins --scope user
  ;;
upgrade)
  claude plugin marketplace update cursor-plugins
  claude plugin update pstack@cursor-plugins --scope user
  ;;
check)
  plugins=$(claude plugin list --json)
  jq -e 'any(.[]; .id == "pstack@cursor-plugins" and .enabled)' <<<"$plugins" >/dev/null
  ;;
*)
  printf 'Usage: claude-plugins.sh install|upgrade|check\n' >&2
  exit 2
  ;;
esac
