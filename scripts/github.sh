#!/bin/bash
# shellcheck source-path=SCRIPTDIR

set -euo pipefail

# shellcheck source=lib/repositories.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/repositories.sh"

dotfiles_dir="$HOME/repo/dotfiles"

if [[ -e "$dotfiles_dir" || -L "$dotfiles_dir" ]]; then
  echo "$dotfiles_dir already exists" >&2
  exit 1
fi

# The project scope lets the CLI manage GitHub Projects.
gh auth status --hostname github.com >/dev/null 2>&1 ||
  gh auth login --hostname github.com --git-protocol https --web --scopes project

# Refresh only a stored login that lacks the scope. Refresh opens the browser even when the scope
# is there, and it cannot change a GH_TOKEN or GITHUB_TOKEN login.
if [[ $(gh auth status --hostname github.com --active --json hosts --jq '.hosts["github.com"][]
  | select(.tokenSource != "GH_TOKEN" and .tokenSource != "GITHUB_TOKEN")
  | (.scopes // "") | split(", ") | index("project") == null') == true ]]; then
  gh auth refresh --hostname github.com --scopes project
fi

clone_repository her0e1c1/dotfiles "$dotfiles_dir"
