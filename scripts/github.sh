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

# The project scope lets the CLI manage GitHub Projects. Classify the active github.com login:
# empty when there is no working one, "project" when it has the scope, "env" for a GH_TOKEN or
# GITHUB_TOKEN without it, which gh auth refresh cannot change, and "stored" otherwise.
auth=$(gh auth status --hostname github.com --active --json hosts --jq '
  .hosts["github.com"][]? | select(.state == "success")
  | if (.scopes // "") | split(", ") | index("project") then "project"
    elif .tokenSource == "GH_TOKEN" or .tokenSource == "GITHUB_TOKEN" then "env"
    else "stored" end')

case $auth in
'') gh auth login --hostname github.com --git-protocol https --web --scopes project ;;
stored) gh auth refresh --hostname github.com --scopes project ;;
env) echo "Cloning with the token in GH_TOKEN or GITHUB_TOKEN. Give it the project scope to manage GitHub Projects." >&2 ;;
esac

clone_repository her0e1c1/dotfiles "$dotfiles_dir"
