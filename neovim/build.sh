#!/usr/bin/env bash

set -euo pipefail
cd "$(dirname "$0")"

docker build --pull -t "${1:-nvim:stable}" --label "com.github.her0e1c1.dotfiles.nvim=$(./version.sh)" .
docker image prune --force --filter label=com.github.her0e1c1.dotfiles.keep >/dev/null
