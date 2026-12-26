#!/usr/bin/env bash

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

sed -i.bak \
  -e "s/^ARG NVIM_VERSION=.*/ARG NVIM_VERSION=$version/" \
  -e "s/^ARG NVIM_SHA256_ARM64=.*/ARG NVIM_SHA256_ARM64=$arm64/" \
  -e "s/^ARG NVIM_SHA256_X86_64=.*/ARG NVIM_SHA256_X86_64=$x86_64/" \
  Dockerfile
rm Dockerfile.bak

image=nvim:update-$$
docker build -t "$image" .
docker run --rm -v "$PWD/nvim:/out" "$image" \
  sh -c 'nvim --headless "+Lazy! sync" +qa && cp ~/.config/nvim/lazy-lock.json /out/'
docker image rm "$image" >/dev/null
