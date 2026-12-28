#!/usr/bin/env bash

set -euo pipefail
cd "$(dirname "$0")"

releases=$(curl -fsSL 'https://api.github.com/repos/neovim/neovim/releases?per_page=20')
release=$(jq '
  [.[]
    | select(.draft == false and .prerelease == false)
    | select(.tag_name | test("^v[0-9]+\\.[0-9]+\\.[0-9]+$"))
    | select((.published_at | fromdate) < now - 7 * 86400)]
  | max_by(.tag_name | ltrimstr("v") | split(".") | map(tonumber))' <<<"$releases")
if [[ $release == null ]]; then
  echo "nvim:update: no stable Neovim release published 7 or more days ago, so nothing was changed" >&2
  exit 1
fi
version=$(jq -r .tag_name <<<"$release")
digest() {
  jq -er --arg name "nvim-linux-$1.tar.gz" \
    '.assets[] | select(.name == $name) | .digest | select(type == "string" and startswith("sha256:")) | ltrimstr("sha256:")' <<<"$release" ||
    {
      echo "nvim:update: $version has no sha256 digest for nvim-linux-$1.tar.gz, so nothing was changed" >&2
      return 1
    }
}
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
