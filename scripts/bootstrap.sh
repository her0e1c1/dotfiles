#!/bin/bash

# First-time setup of a machine: clone the repository, then run every phase.

set -euo pipefail

# curl pipes this file into bash. The function makes bash read all of it before any command
# can consume the rest from stdin.
main() {
  local dotfiles_dir=~/dotfiles phase

  [[ -d "$dotfiles_dir" ]] || git clone https://github.com/her0e1c1/dotfiles.git "$dotfiles_dir"

  for phase in install sync system; do
    bash "$dotfiles_dir/scripts/$phase.sh" "$@"
  done
}

main "$@"
