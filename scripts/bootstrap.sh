#!/bin/bash

set -euo pipefail

error() {
  echo "❌ Error: $1" >&2
  exit 1
}

main() {
  local dotfiles_dir=~/dotfiles phase installer

  if [[ ! -e "$dotfiles_dir/.git" ]]; then
    if ! command -v git >/dev/null && command -v apt-get >/dev/null; then
      sudo apt-get update
      sudo apt-get install -y git
    fi
    if [[ $OSTYPE == darwin* ]] && ! xcode-select -p >/dev/null 2>&1; then
      installer=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh) ||
        error "Failed to download the Homebrew installer"
      /bin/bash -c "$installer" || error "The Homebrew installer failed"
    fi
    git clone https://github.com/her0e1c1/dotfiles.git "$dotfiles_dir"
  fi

  for phase in install sync system; do
    bash "$dotfiles_dir/scripts/$phase.sh" "$@"
  done
}

((EUID != 0)) || error "Run this as the user to set up, not as root or with sudo"

if { : </dev/tty; } 2>/dev/null; then
  main "$@" </dev/tty
else
  main "$@"
fi
