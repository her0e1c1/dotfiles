#!/usr/bin/env bash

set -euo pipefail

# The dotfiles step links the skills into ~/.agents/skills. Claude Code reads
# ~/.claude/skills, so point it at the same directory.
link="$HOME/.claude/skills"
if [[ -e "$link" && ! -L "$link" ]]; then
  printf 'Cannot link skills: %s already exists and is not a symbolic link\n' "$link" >&2
  exit 1
fi
mkdir -p "${link%/*}"
ln -sfn "$HOME/.agents/skills" "$link"

# Install pstack with Claude Code's plugin manager so its agents load too and
# `claude plugin update` can track new releases.
if ! command -v claude >/dev/null; then
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
  exit 0
fi
# Each command is a no-op when the marketplace or plugin is already present.
claude plugin marketplace add cursor/plugins
claude plugin marketplace update cursor-plugins
claude plugin install pstack@cursor-plugins --scope user
claude plugin update pstack@cursor-plugins --scope user
