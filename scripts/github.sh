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

gh auth status --hostname github.com >/dev/null 2>&1 ||
  gh auth login --hostname github.com --git-protocol https --web

# The project scope lets the CLI manage GitHub Projects.
gh auth refresh --hostname github.com --scopes project

clone_repository her0e1c1/dotfiles "$dotfiles_dir"
