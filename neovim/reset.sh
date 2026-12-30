#!/usr/bin/env bash

set -euo pipefail

IFS= read -r -p "Remove nvim-cache and nvim-state? [y/N] " reply
if [[ $reply == [yY] ]]; then
  docker volume rm nvim-cache nvim-state
fi
