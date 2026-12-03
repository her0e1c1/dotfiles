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

# doctor must repair a missing link and remove a leftover one.
rm ~/.tmux.conf
ln -s ~/dotfiles/gone ~/.leftover
# A local run copies a checkout with edits, which doctor cannot fix, so ignore its exit status.
output=$(./scripts/doctor.sh wsl 2>&1 || true)
echo "$output"
grep -q "Not linked: ~/.tmux.conf" <<<"$output"
grep -q "Removed broken link: ~/.leftover" <<<"$output"
test -L ~/.tmux.conf
test ! -L ~/.leftover
output=$(./scripts/doctor.sh wsl 2>&1 || true)
echo "$output"
grep -q "Checking wsl" <<<"$output"
if grep -qE "Not linked|broken link|Missing|Fixing" <<<"$output"; then exit 1; fi

# A directory where a link belongs cannot be fixed, so doctor must report it and fail.
rm ~/.tigrc
mkdir ~/.tigrc
if output=$(./scripts/doctor.sh wsl 2>&1); then exit 1; fi
echo "$output"
grep -q "is a directory" <<<"$output"
grep -q "Problems left" <<<"$output"
rmdir ~/.tigrc
./scripts/sync.sh wsl --step dotfiles

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"
