#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR"
  export PATH="$BATS_TEST_DIRNAME/bin:$PATH"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  unset GCP_TARGET KUBECONFIG
  mkdir "$HOME/work"
  cd -- "$HOME/work" || return
}

teardown() {
  containers | xargs -r docker rm -fv
}

containers() {
  docker ps -q --filter "volume=$PWD"
}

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
  grep -F -- "run --rm -q -T --name gcp -p 127.0.0.1:8080:8080 -v $PWD:$PWD -w $PWD gcloud kubectl version" <<<"$output"
  PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../../gcp/run.sh" kubectl version
  grep -F -- "run --rm -q -T --name gcp -v $PWD:$PWD" <<<"$output"
}

@test "a published port answers on host loopback and closes with the gcp container" {
  port=$((20000 + RANDOM % 10000))
  set -m
  "$BATS_TEST_DIRNAME/../../gcp/run.sh" --publish "$port" /usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3 \
    -m http.server "$port" --bind 0.0.0.0 </dev/null >/dev/null 2>&1 3>&- &
  for _ in {1..30}; do
    curl -fsS -o /dev/null "http://127.0.0.1:$port/" && break
    sleep 1
  done
  curl -fsS -o /dev/null "http://127.0.0.1:$port/"
  [[ $(docker inspect --format '{{.Name}} {{index .Config.Labels "com.docker.compose.project"}}' "$(containers)") == '/gcp gcp' ]] || return
  [[ $(docker port "$(containers)") == "$port/tcp -> 127.0.0.1:$port" ]] || return
  kill -s TERM -- "-$!"
  for _ in {1..10}; do
    [[ -n $(containers) ]] || break
    sleep 1
  done
  run ! curl -fsS -o /dev/null "http://127.0.0.1:$port/"
}
