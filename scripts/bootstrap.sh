#!/bin/bash

# First-time setup of a machine: clone the repository, then run every phase.

set -euo pipefail

# curl pipes this file into bash. The function makes bash read all of it before any command
# can consume the rest from stdin.
main() {
  local dotfiles_dir=~/dotfiles phase

  if [[ ! -d "$dotfiles_dir" ]]; then
    # A new Debian or Ubuntu can lack Git, which the clone needs before the install phase adds it.
    if ! command -v git >/dev/null && command -v apt-get >/dev/null; then
      sudo apt-get update
      sudo apt-get install -y git
    fi
    git clone https://github.com/her0e1c1/dotfiles.git "$dotfiles_dir"
  fi

  for phase in install sync system; do
    bash "$dotfiles_dir/scripts/$phase.sh" "$@"
  done
}

main "$@"
