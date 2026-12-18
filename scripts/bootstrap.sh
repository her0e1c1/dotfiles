#!/bin/bash

# First-time setup of a machine: clone the repository, then run every phase.

set -euo pipefail

# The error of scripts/lib/common.sh, which is not cloned yet.
error() {
  echo "❌ Error: $1" >&2
  exit 1
}

# curl pipes this file into bash. The function makes bash read all of it before any command
# can consume the rest from stdin.
main() {
  local dotfiles_dir=~/dotfiles phase installer path

  if [[ ! -d "$dotfiles_dir" ]]; then
    # A new Debian or Ubuntu can lack Git, which the clone needs before the install phase adds it.
    if ! command -v git >/dev/null && command -v apt-get >/dev/null; then
      sudo apt-get update
      sudo apt-get install -y git
    fi
    # A new Mac's /usr/bin/git only opens the Command Line Tools dialog and fails. The Homebrew
    # installer, which the install phase needs anyway, installs those tools without the dialog.
    if [[ $OSTYPE == darwin* ]] && ! xcode-select -p >/dev/null 2>&1; then
      # Download before running. bash -c runs the empty output of a failed curl and succeeds.
      installer=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh) ||
        error "Failed to download the Homebrew installer"
      /bin/bash -c "$installer" || error "The Homebrew installer failed"
    fi
    git clone https://github.com/her0e1c1/dotfiles.git "$dotfiles_dir"
  fi
  # An existing directory can be empty, unrelated, or an old checkout. Stop before a phase runs.
  for path in .git scripts/install.sh scripts/sync.sh scripts/system.sh home; do
    [[ -e "$dotfiles_dir/$path" ]] ||
      error "$dotfiles_dir has no $path. Move it away and run this again to clone it."
  done

  for phase in install sync system; do
    bash "$dotfiles_dir/scripts/$phase.sh" "$@"
  done
}

# Each phase sets up the account that runs it, so stop before the clone if that is root. The steps
# that need administrator rights run sudo themselves.
((EUID != 0)) || error "Run this as the user to set up, not as root or with sudo"

# Under curl, stdin is the pipe, so prompts such as Homebrew's sudo password could not read the
# user's answer. Give main the terminal when there is one. CI has none. A redirect on the call,
# unlike exec, keeps bash reading the rest of this file from the pipe.
if { : </dev/tty; } 2>/dev/null; then
  main "$@" </dev/tty
else
  main "$@"
fi
