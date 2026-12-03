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

# doctor must fail on a missing link and a leftover one, and stop reporting them once fixed.
rm ~/.tmux.conf
ln -s ~/dotfiles/gone ~/.leftover
if output=$(./scripts/doctor.sh wsl 2>&1); then exit 1; fi
echo "$output"
grep -q "Not linked: ~/.tmux.conf" <<<"$output"
grep -q "Broken link: ~/.leftover" <<<"$output"
rm ~/.leftover
./scripts/sync.sh wsl --step dotfiles
# A local run copies a checkout with edits, so assert on the other findings only.
output=$(./scripts/doctor.sh wsl 2>&1 || true)
echo "$output"
grep -q "Checking wsl" <<<"$output"
if grep -qE "Not linked|Broken link|Missing" <<<"$output"; then exit 1; fi

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"
