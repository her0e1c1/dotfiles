#!/usr/bin/env bats

# Test docker_remove_all with a docker stub. The real docker would delete every container, network
# and volume of the machine that runs the tests.

# For run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" STUB="$BATS_TEST_TMPDIR/stub"
  mkdir "$HOME" "$STUB"
  # Lists the IDs in $STUB/<kind>, fails a command that matches $FAILING, and logs each removal.
  cat >"$STUB/docker" <<'STUB'
#!/bin/bash
# shellcheck disable=SC2254
case $* in $FAILING) echo "docker: $*: failed" >&2; exit 17 ;; esac
case $1 in
  ps) cat "$STUB/container" ;;
  network | volume) [[ $2 == ls ]] && cat "$STUB/$1" || echo "$*" >>"$STUB/removed" ;;
  rm) echo "$*" >>"$STUB/removed" ;;
esac
STUB
  chmod +x "$STUB/docker"
  touch "$STUB/container" "$STUB/network" "$STUB/volume" "$STUB/removed"
}

# Runs docker_remove_all with the stub first on PATH, since xargs runs docker from PATH. /bin/bash
# is Bash 3.2 on macOS.
remove_all() {
  FAILING=${1:-none} /bin/bash -c '. "$0" >/dev/null; PATH="$STUB:$PATH"; docker_remove_all' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" 2>&1
}

@test "docker_remove_all says that nothing is left when every list is empty" {
  run -0 remove_all
  [[ $output == $'No containers to remove\nNo custom networks to remove\nNo volumes to remove' ]]
}

@test "docker_remove_all removes every listed container, network and volume" {
  echo c1 >"$STUB/container"
  echo n1 >"$STUB/network"
  printf 'v1\nv2\n' >"$STUB/volume"
  run -0 remove_all
  diff -u - "$STUB/removed" <<'LOG'
rm -f c1
network rm -f n1
volume rm -f v1 v2
LOG
}

@test "docker_remove_all names the list that failed, removes nothing from it, and goes on" {
  echo c1 >"$STUB/container"
  echo v1 >"$STUB/volume"
  run -1 remove_all 'network ls*'
  [[ $output == *"Failed to list custom networks"* ]]
  [[ $output != *"No custom networks to remove"* ]]
  diff -u - "$STUB/removed" <<'LOG'
rm -f c1
volume rm -f v1
LOG
}

@test "docker_remove_all fails when a removal fails after the others" {
  echo c1 >"$STUB/container"
  echo v1 >"$STUB/volume"
  run -1 remove_all 'rm -f c1'
  [[ $output == *"docker: rm -f c1: failed"* ]]
  diff -u - "$STUB/removed" <<<'volume rm -f v1'
}
