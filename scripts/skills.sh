#!/usr/bin/env bash

set -euo pipefail

# Install pstack with each CLI's plugin manager so its agents load too.
if command -v claude >/dev/null; then
  claude plugin install pstack --marketplace cursor/plugins
  claude plugin marketplace update cursor-plugins
  claude plugin update pstack@cursor-plugins
else
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
fi

# cursor/plugins has no official Codex build of pstack, so Codex uses a community port.
if command -v codex >/dev/null; then
  codex plugin marketplace add michael-denyer/pstack-claude
  codex plugin marketplace upgrade pstack-claude
  codex plugin add pstack@pstack-claude
else
  printf 'Skipping Codex plugins: codex command not found\n' >&2
fi
