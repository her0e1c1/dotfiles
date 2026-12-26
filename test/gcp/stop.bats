#!/usr/bin/env bats
# bats file_tags=host

setup() {
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR"
  export PATH="$BATS_TEST_DIRNAME/bin:$PATH"
  mkdir "$HOME/work"
  cd -- "$HOME/work" || return
}

teardown() {
  containers | xargs -r docker rm -fv
}

containers() {
  docker ps -q --filter "volume=$PWD"
}

expect_stop() {
  set -m
  "$BATS_TEST_DIRNAME/../../gcp/run.sh" sleep 60 </dev/null 3>&- &
  for _ in {1..30}; do
    [[ -z $(containers) ]] || break
    sleep 1
  done
  [[ -n $(containers) ]] || return 1
  kill -s "$1" -- "-$!"
  for _ in {1..10}; do
    [[ -n $(containers) ]] || return 0
    sleep 1
  done
  return 1
}

@test "SIGTERM, which timeout sends, stops the container" {
  expect_stop TERM
}

@test "SIGHUP, which a closed terminal sends, stops the container" {
  expect_stop HUP
}
