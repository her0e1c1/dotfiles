#!/usr/bin/env bash

# Usage: claude-plugins.sh install|upgrade|check

set -euo pipefail

# Install pstack with Claude Code's plugin manager so its agents load too.
if ! command -v claude >/dev/null; then
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
  exit 0
fi

# Add the marketplace at the cursor/plugins commit that home/.claude/settings.json pins. Claude
# Code ignores a marketplace added from any other source, so a new pin needs this again. Adding
# it rewrites settings.json, which keeps its keys in Claude Code's order so the checkout stays clean.
add_marketplace() {
  local settings ref
  settings="$(dirname -- "${BASH_SOURCE[0]}")/../home/.claude/settings.json"
  ref=$(sed -n 's/.*"ref": "\([0-9a-f]\{40\}\)".*/\1/p' "$settings")
  claude plugin marketplace add "cursor/plugins#${ref:?No pinned ref in $settings}"
}

case ${1:-} in
install)
  # Each command is a no-op when the marketplace or plugin is already present.
  add_marketplace
  claude plugin install pstack@cursor-plugins --scope user
  ;;
upgrade)
  add_marketplace
  claude plugin update pstack@cursor-plugins --scope user
  ;;
check)
  installed=$(claude plugin list)
  # After a new pin, pstack is still listed but fails to load until the marketplace is added again.
  awk -v RS= '/pstack@cursor-plugins/ && /Status: ✔ enabled/ { ok = 1 } END { exit !ok }' <<<"$installed"
  ;;
*)
  printf 'Usage: claude-plugins.sh install|upgrade|check\n' >&2
  exit 2
  ;;
esac
