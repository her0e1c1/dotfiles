#!/usr/bin/env bats
# The launcher runs on the host. The container runs every file without this tag.
# bats file_tags=host

setup() {
  # Docker finds its endpoint through its own config. Without ~/dotfiles, run.sh must use its own checkout.
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR"
  export PATH="$BATS_TEST_DIRNAME/bin:$PATH"
  mkdir "$HOME/work"
  cd -- "$HOME/work" || return
}

teardown() {
  # The image declares /root/.config as a volume, which only -v removes with the container.
  containers | xargs -r docker rm -fv
}

containers() {
  docker ps -q --filter "volume=$PWD"
}

expect_stop() {
  # Give the launcher its own process group, so the signal does not reach bats.
  set -m
  # Close the descriptor that bats waits on, in case the launcher outlives a failed test.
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
