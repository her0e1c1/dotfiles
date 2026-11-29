#!/bin/bash

set -euo pipefail

export TARGET=macos-server
if [[ -n "${BASH_SOURCE[0]:-}" ]]; then
  exec bash "$(dirname -- "${BASH_SOURCE[0]}")/install.sh"
fi

installer=$(curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh)
exec bash -s <<<"$installer"
