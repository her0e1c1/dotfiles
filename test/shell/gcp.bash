export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"

copy_cli() {
  local gcp="$BATS_TEST_DIRNAME/../../gcp"
  cp -R "$gcp"/{bin,src,.env.example,compose.yaml,shell.bash} "$1/"
  ln -sfn "$gcp/.venv" "$1/.venv"
}

stub_cloud() {
  local dir="$BATS_TEST_TMPDIR/cloud-bin"
  mkdir -p "$dir"
  REAL_DOCKER=$(command -v docker)
  export REAL_DOCKER
  export PATH="$dir:$PATH"
  cat >"$dir/docker" <<'DOCKER'
#!/usr/bin/env bash
set -eu
[[ $1 == compose && $3 == gcp ]]
if [[ $8 == config ]]; then
  exec "$REAL_DOCKER" "$@"
fi
while [[ $1 != gcloud ]]; do shift; done
shift
exec "$BATS_TEST_TMPDIR/cloud" "$@"
DOCKER
  chmod +x "$dir/docker"
}
