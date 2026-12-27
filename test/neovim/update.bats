#!/usr/bin/env bats

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)
  mkdir -p "$tmp/bin" "$tmp/neovim"
  cp "$BATS_TEST_DIRNAME/../../neovim/update.sh" "$tmp/neovim/"
  printf '%s\n' 'FROM scratch' 'ARG NVIM_VERSION=v0.1.0' 'ARG NVIM_SHA256_ARM64=old-arm' 'ARG NVIM_SHA256_X86_64=old-x86' >"$tmp/neovim/Dockerfile"
  cp "$tmp/neovim/Dockerfile" "$tmp/Dockerfile.orig"
  printf '[]' >"$tmp/releases.json"
  cat >"$tmp/bin/curl" <<CURL
#!/usr/bin/env bash
cat "$tmp/releases.json"
CURL
  cat >"$tmp/bin/docker" <<DOCKER
#!/usr/bin/env bash
echo "\$1" >>"$tmp/docker.log"
DOCKER
  chmod +x "$tmp/bin/curl" "$tmp/bin/docker"
  PATH="$tmp/bin:$PATH"
}

days_ago() {
  jq -nr --argjson days "$1" 'now - $days * 86400 | todate'
}

release() {
  local tag=$1 days=$2 extra=${3:-'{}'}
  jq -n --arg tag "$tag" --arg published "$(days_ago "$days")" --argjson extra "$extra" '{
    tag_name: $tag, draft: false, prerelease: false, published_at: $published,
    assets: [
      {name: "nvim-linux-arm64.tar.gz", digest: "sha256:arm-\($tag)"},
      {name: "nvim-linux-x86_64.tar.gz", digest: "sha256:x86-\($tag)"}
    ]} + $extra'
}

releases() {
  jq -s . >"$tmp/releases.json"
}

update() {
  run "$tmp/neovim/update.sh"
  echo "$output"
}

pinned() {
  grep -q "^ARG NVIM_VERSION=$1\$" "$tmp/neovim/Dockerfile" &&
    grep -q "^ARG NVIM_SHA256_ARM64=arm-$1\$" "$tmp/neovim/Dockerfile" &&
    grep -q "^ARG NVIM_SHA256_X86_64=x86-$1\$" "$tmp/neovim/Dockerfile"
}

unchanged() {
  cmp -s "$tmp/Dockerfile.orig" "$tmp/neovim/Dockerfile" && [[ ! -e $tmp/docker.log ]]
}

@test "drafts, prereleases and releases newer than 7 days are skipped" {
  {
    release v0.13.0 1
    release v0.99.0-rc1 30 '{"prerelease": true}'
    release v0.98.0 30 '{"draft": true}'
    release v0.97.0 30 '{"prerelease": true}'
    release nightly 30
    release v0.12.6 8
  } | releases
  update
  [[ $status -eq 0 ]]
  pinned v0.12.6
}

@test "the highest version wins regardless of listing order and publication date" {
  {
    release v0.11.7 8
    release v0.12.10 20
    release v0.12.9 10
  } | releases
  update
  [[ $status -eq 0 ]]
  pinned v0.12.10
}

@test "a release just under 7 days old is skipped and one just over it is chosen" {
  {
    release v0.12.7 6.99
    release v0.12.6 7.01
  } | releases
  update
  [[ $status -eq 0 ]]
  pinned v0.12.6
}

@test "no candidate leaves the files unchanged and says why" {
  {
    release v0.13.0 1
    release v0.99.0-rc1 30 '{"prerelease": true}'
  } | releases
  update
  [[ $status -eq 1 && $output == *"no stable Neovim release"* ]]
  unchanged
}

@test "a release without both digests leaves the files unchanged and says why" {
  release v0.12.6 8 '{"assets": [{"name": "nvim-linux-arm64.tar.gz", "digest": "sha256:arm"}, {"name": "nvim-linux-x86_64.tar.gz", "digest": null}]}' | releases
  update
  [[ $status -eq 1 && $output == *"v0.12.6 has no sha256 digest for nvim-linux-x86_64.tar.gz"* ]]
  unchanged
}
