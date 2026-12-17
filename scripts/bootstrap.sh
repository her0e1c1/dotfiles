#!/bin/bash

# First-time setup of a machine: clone the repository, then run every phase.

set -euo pipefail

# The error of scripts/lib/common.sh, which is not cloned yet.
error() {
  echo "❌ Error: $1" >&2
  exit 1
}

# Stop before any phase changes the machine unless DIR is a clone of this repository with the files
# the phases run and link. An earlier attempt or another tool can leave an empty, outdated, or
# unrelated directory at ~/dotfiles. The origin test is is_clone from scripts/lib/repositories.sh,
# which must not be sourced from a directory that is not checked yet.
# Usage: check_checkout DIR
check_checkout() {
  local path
  [[ -e "$1/.git" && "$(git -C "$1" config --get remote.origin.url)" =~ [/@]github\.com[:/]her0e1c1/dotfiles(\.git)?$ ]] ||
    error "$1 is not a clone of her0e1c1/dotfiles. Move it away and run this again to clone it."
  for path in scripts/install.sh scripts/sync.sh scripts/system.sh home/; do
    [[ -e "$1/$path" ]] ||
      error "$1 has no $path. Update it with git -C $1 pull, or move it away and run this again."
  done
}

# curl pipes this file into bash. The function makes bash read all of it before any command
# can consume the rest from stdin.
main() {
  local dotfiles_dir=~/dotfiles phase installer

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
  check_checkout "$dotfiles_dir"

  for phase in install sync system; do
    bash "$dotfiles_dir/scripts/$phase.sh" "$@"
  done
}

# Under curl, stdin is the pipe, so prompts such as Homebrew's sudo password could not read the
# user's answer. Give main the terminal when there is one. CI has none. A redirect on the call,
# unlike exec, keeps bash reading the rest of this file from the pipe.
if { : </dev/tty; } 2>/dev/null; then
  main "$@" </dev/tty
else
  main "$@"
fi
