#!/usr/bin/env bash

set -euo pipefail

marketplace_repo=michael-denyer/pstack-claude
marketplace_name=${marketplace_repo##*/}
plugin_id=pstack@$marketplace_name

if command -v claude >/dev/null; then
  claude plugin marketplace add "$marketplace_repo"
  claude plugin marketplace update "$marketplace_name"
  claude plugin install "$plugin_id" --scope user
  claude plugin update "$plugin_id" --scope user
else
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
fi

if command -v codex >/dev/null; then
  codex plugin marketplace add "$marketplace_repo"
  codex plugin marketplace upgrade "$marketplace_name"
  # Codex also uses plugin add to reinstall from the refreshed marketplace.
  codex plugin add "$plugin_id"
else
  printf 'Skipping Codex plugins: codex command not found\n' >&2
fi
