#!/bin/bash

set -euo pipefail

dotfiles_dir="$HOME/repo/dotfiles"
dotfiles_url="https://github.com/her0e1c1/dotfiles.git"

if [[ -e "$dotfiles_dir" || -L "$dotfiles_dir" ]]; then
  echo "$dotfiles_dir already exists" >&2
  exit 1
fi

gh auth status --hostname github.com >/dev/null 2>&1 ||
  gh auth login --hostname github.com --git-protocol https --web

# The project scope lets the CLI manage GitHub Projects.
gh auth refresh --hostname github.com --scopes project

# Reuse the GitHub CLI login for HTTPS operations in the development checkout.
git clone -c 'credential.https://github.com.helper=' \
  -c 'credential.https://github.com.helper=!gh auth git-credential' \
  "$dotfiles_url" "$dotfiles_dir"
