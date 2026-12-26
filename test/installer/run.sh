#!/usr/bin/env bash

set -euo pipefail

repo=$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)
bats=$(mise -C "$repo" which bats)
bats=${bats%/bin/bats}

docker run --rm -v "$repo:/src:ro" -v "$bats:/opt/bats:ro" ubuntu:24.04 bash -euo pipefail -c '
  /opt/bats/bin/bats --print-output-on-failure /src/test/installer/root.bats

  apt-get update
  apt-get install -y sudo
  useradd -m ci
  echo "ci ALL=(ALL) NOPASSWD:ALL" >/etc/sudoers.d/ci
  exec sudo -u ci -H /opt/bats/bin/bats --print-output-on-failure /src/test/installer/wsl.bats
'
