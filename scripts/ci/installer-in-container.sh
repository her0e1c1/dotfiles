#!/usr/bin/env bash

# Runs inside the container that installer.sh starts.

set -euo pipefail

# The scripts call sudo, which the bare image lacks.
apt-get update
apt-get install -y sudo

cp -r /src ~/dotfiles
cd ~/dotfiles
./scripts/bootstrap.sh wsl
test -L ~/.tmux.conf

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"
