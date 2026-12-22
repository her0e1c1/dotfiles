#!/usr/bin/env bash

# Test the wsl installer on a bare Ubuntu image, like a fresh machine.

set -euo pipefail

repo=$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)
# bats is plain Bash, so the container runs the locked version of the host and installs nothing for it.
bats=$(mise -C "$repo" which bats)
bats=${bats%/bin/bats}

# Mount read-only so the tests cannot modify the checkout.
docker run --rm -v "$repo:/src:ro" -v "$bats:/opt/bats:ro" ubuntu:24.04 bash -euo pipefail -c '
  /opt/bats/bin/bats --print-output-on-failure /src/tests/installer/root.bats

  # The scripts call sudo, which the bare image lacks.
  apt-get update
  apt-get install -y sudo
  # Run the rest as a usual user whose home starts from the /etc/skel startup files, as on WSL. CI
  # has no one to type a sudo password. useradd leaves the login shell at /bin/sh, so the shell
  # step must change it for this user.
  useradd -m ci
  echo "ci ALL=(ALL) NOPASSWD:ALL" >/etc/sudoers.d/ci
  exec sudo -u ci -H /opt/bats/bin/bats --print-output-on-failure /src/tests/installer/wsl.bats
'
