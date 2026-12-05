#!/usr/bin/env bash

# Pin the Dockerfile to the newest Neovim release that is at least 7 days old and to the newest
# LazyVim starter commit, then write lazy-lock.json from the newest commit of every plugin.
#
# Usage: TARGETARCH=arm64|x86_64 update.sh

set -euo pipefail
cd "$(dirname "$0")"

release=$(curl -fsSL 'https://api.github.com/repos/neovim/neovim/releases?per_page=20' | jq '
  [.[] | select((.tag_name | test("^v[0-9]")) and (.published_at | fromdate) < now - 7 * 86400)][0]')
# GitHub publishes a sha256 digest for every release asset.
digest() {
  jq -er --arg name "nvim-linux-$1.tar.gz" \
    '.assets[] | select(.name == $name) | .digest | ltrimstr("sha256:")' <<<"$release"
}
version=$(jq -er .tag_name <<<"$release")
arm64=$(digest arm64)
x86_64=$(digest x86_64)
starter=$(git ls-remote https://github.com/LazyVim/starter HEAD | cut -f1)

sed -i.bak \
  -e "s/^ARG NVIM_VERSION=.*/ARG NVIM_VERSION=$version/" \
  -e "s/^ARG NVIM_SHA256_ARM64=.*/ARG NVIM_SHA256_ARM64=$arm64/" \
  -e "s/^ARG NVIM_SHA256_X86_64=.*/ARG NVIM_SHA256_X86_64=$x86_64/" \
  -e "s/^ARG LAZYVIM_STARTER_COMMIT=.*/ARG LAZYVIM_STARTER_COMMIT=$starter/" \
  Dockerfile
rm Dockerfile.bak

# The base stage has no lockfile, so Lazy! sync installs every plugin at its newest commit.
image=nvim:update-$$
docker build --target base --build-arg "TARGETARCH=$TARGETARCH" -t "$image" .
docker run --rm -v "$PWD:/out" "$image" \
  sh -c 'nvim --headless "+Lazy! sync" +qa && cp ~/.config/nvim/lazy-lock.json /out/'
docker image rm "$image" >/dev/null
