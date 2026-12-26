#!/usr/bin/env bats
# mise and Docker run on the host. The container runs every file without this tag.
# bats file_tags=host

# Check how the port-forward task and the launcher's --publish open a port on the host. Stubs stand
# in for the launcher and Docker, and a web server in the container stands in for kubectl, so no
# test reaches a cluster.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  # Docker finds its endpoint through its own config, and mise keeps its tools below the real home.
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  unset GCP_TARGET KUBECONFIG
  mkdir "$HOME/work"
  cd -- "$HOME/work" || return
}

teardown() {
  # The image declares /root/.config as a volume, which only -v removes with the container.
  containers | xargs -r docker rm -fv
}

# Only the test that runs the launcher for real mounts this directory.
containers() {
  docker ps -q --filter "volume=$PWD"
}

# Runs the task with a stub launcher that prints one argument per line.
port_forward() {
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" .
  printf '#!/bin/sh\nprintf "%%s\\n" "$@"\n' >run.sh
  chmod +x run.sh
  run --separate-stderr mise run -q port-forward "$@"
}

expect_lines() {
  diff -u - <(echo "$output")
}

@test "port-forward publishes the local port and passes the rest to kubectl" {
  port_forward -n staging --context=gke_demo svc/web 8080:80
  expect_lines <<'EOF'
--publish
8080
kubectl
port-forward
--address
0.0.0.0
--namespace
staging
--context
gke_demo
svc/web
8080:80
EOF
}

@test "the launcher publishes the port on host loopback only when asked" {
  mkdir bin
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$*"\n' >bin/docker
  chmod +x bin/docker
  PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../../gcp/run.sh" --publish 8080 kubectl version
  grep -F -- "run --rm -q -p 127.0.0.1:8080:8080 -e TINI_KILL_PROCESS_GROUP=1 -v $PWD:$PWD -w $PWD gcloud bash -c" <<<"$output"
  grep -F -- "run.sh kubectl version" <<<"$output"
  PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../../gcp/run.sh" kubectl version
  grep -F -- "run --rm -q -e TINI_KILL_PROCESS_GROUP=1 -v $PWD:$PWD" <<<"$output"
}

@test "a published port answers on host loopback and closes with the container" {
  port=$((20000 + RANDOM % 10000))
  # Give the launcher its own process group, so the signal does not reach bats.
  set -m
  # The Google Cloud CLI image ships Python for gcloud. Its web server listens as kubectl would.
  # Close the descriptor that bats waits on, in case the launcher outlives a failed test.
  "$BATS_TEST_DIRNAME/../../gcp/run.sh" --publish "$port" /usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3 \
    -m http.server "$port" --bind 0.0.0.0 </dev/null >/dev/null 2>&1 3>&- &
  for _ in {1..30}; do
    curl -fsS -o /dev/null "http://127.0.0.1:$port/" && break
    sleep 1
  done
  curl -fsS -o /dev/null "http://127.0.0.1:$port/"
  [[ $(docker port "$(containers)") == "$port/tcp -> 127.0.0.1:$port" ]] || return
  kill -s TERM -- "-$!"
  for _ in {1..10}; do
    [[ -n $(containers) ]] || break
    sleep 1
  done
  run ! curl -fsS -o /dev/null "http://127.0.0.1:$port/"
}
