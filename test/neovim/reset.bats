#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  reset_script="$BATS_TEST_DIRNAME/../../neovim/reset.sh"
  cat >"$BATS_TEST_TMPDIR/docker" <<'DOCKER'
#!/usr/bin/env bash
printf '<%s>' "$@" >>"$BATS_TEST_TMPDIR/docker.log"
if [[ -n ${DOCKER_ERROR:-} ]]; then
  echo "$DOCKER_ERROR" >&2
  exit 42
fi
DOCKER
  chmod +x "$BATS_TEST_TMPDIR/docker"
  PATH="$BATS_TEST_TMPDIR:$PATH"
}

@test "an empty, negative or unrecognized reply leaves Docker untouched" {
  for reply in '' n N yes; do
    run -0 "$reset_script" <<<"$reply"
    [[ ! -e $BATS_TEST_TMPDIR/docker.log ]]
  done
}

@test "y removes only the Neovim cache and state volumes" {
  run -0 "$reset_script" <<<y
  [[ $(<"$BATS_TEST_TMPDIR/docker.log") == '<volume><rm><nvim-cache><nvim-state>' ]]
}

@test "Y confirms and preserves Docker's error message and exit status" {
  DOCKER_ERROR="volume nvim-state is in use" run -42 --separate-stderr "$reset_script" <<<Y
  [[ $stderr == "volume nvim-state is in use" ]]
}
