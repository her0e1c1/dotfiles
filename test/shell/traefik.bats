#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
}

start() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null
    docker() {
      case $1 in
      ps) echo "${RUNNING-}" ;;
      run)
        echo "docker $*"
        return "${RUN_STATUS:-0}"
        ;;
      esac
    }
    traefik_start "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "traefik_start fails when the container does not start, and the next call tries again" {
  RUN_STATUS=125 run -125 start
  run -0 start 9999
  [[ $output == *"docker run "*" -p 127.0.0.1:9999:80 "* ]]
}

@test "traefik_start leaves an existing container alone" {
  RUNNING=c1 run -0 start
  [[ -z $output ]]
}
