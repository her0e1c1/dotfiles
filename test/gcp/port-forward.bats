#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0
load cli

setup() {
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR"
  export PATH="$BATS_TEST_DIRNAME/bin:$PATH"
  unset GCP_TARGET KUBECONFIG
  mkdir "$HOME/work"
  cd -- "$HOME/work" || return
}

teardown() {
  [[ -n ${server_started:-} ]] || return 0
  containers | xargs -r docker rm -fv
}

containers() {
  docker ps -q --filter "volume=$PWD"
}

port_forward() {
  setup_cli
  printf '#!/bin/sh\nprintf "%%s\\n" "$@"\n' >run.sh
  chmod +x run.sh
  run --separate-stderr ./cli.sh gke port-forward "$@"
}

expect_lines() {
  diff -u - <(echo "$output")
}

@test "port-forward publishes the local port and passes the rest to kubectl" {
  port_forward -n staging --context=gke_demo svc/web 8080:80
  [[ $status == 0 ]]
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

@test "port-forward also accepts options after the resource and a single port" {
  port_forward svc/web --namespace=dev 5432 --context 'test context'
  [[ $status == 0 ]]
  expect_lines <<'EOF'
--publish
5432
kubectl
port-forward
--address
0.0.0.0
--namespace
dev
--context
test context
svc/web
5432
EOF
}

@test "port-forward rejects missing values, extra arguments and address overrides before Docker" {
  for args in 'svc/web 80 --namespace' 'svc/web 80 --address 0.0.0.0' 'svc/web' 'svc/web 80 81'; do
    read -ra words <<<"$args"
    port_forward "${words[@]}"
    [[ $status == 2 && -z $output && $stderr == *Error:* ]] || return 1
  done
}

@test "port-forward rejects every empty or repeated context and namespace before kubectl" {
  setup_cli
  printf '#!/bin/sh\ntouch launched\n' >run.sh
  chmod +x run.sh
  for option in --context --namespace; do
    run -2 ./cli.sh gke port-forward "$option=" svc/web 8080:80
    run -2 ./cli.sh gke port-forward "$option" --help svc/web 8080:80
    run -2 ./cli.sh gke port-forward "$option=" "$option" dev svc/web 8080:80
    run -2 ./cli.sh gke port-forward "$option" dev "$option" prod svc/web 8080:80
  done
  run -2 ./cli.sh gke port-forward -n dev --namespace prod svc/web 8080:80
  test ! -e launched
}

@test "the launcher publishes the port on host loopback only when asked" {
  mkdir bin
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$*"\n' >bin/docker
  chmod +x bin/docker
  PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../../gcp/run.sh" --publish 8080 kubectl version
  grep -F -- "run --rm -q -T -p 127.0.0.1:8080:8080 -v $PWD:$PWD -w $PWD gcloud kubectl version" <<<"$output"
  PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../../gcp/run.sh" kubectl version
  grep -F -- "run --rm -q -T -v $PWD:$PWD" <<<"$output"
}

@test "a published port stays open during another CLI command and closes with its container" {
  port=$((20000 + RANDOM % 10000))
  server_started=true
  set -m
  "$BATS_TEST_DIRNAME/../../gcp/run.sh" --publish "$port" /usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3 \
    -m http.server "$port" --bind 0.0.0.0 </dev/null >/dev/null 2>&1 3>&- &
  for _ in {1..30}; do
    curl -fsS -o /dev/null "http://127.0.0.1:$port/" && break
    sleep 1
  done
  "$BATS_TEST_DIRNAME/../../gcp/run.sh" true </dev/null
  curl -fsS -o /dev/null "http://127.0.0.1:$port/"
  [[ $(docker port "$(containers)") == "$port/tcp -> 127.0.0.1:$port" ]] || return
  kill -s TERM -- "-$!"
  for _ in {1..10}; do
    [[ -n $(containers) ]] || break
    sleep 1
  done
  run ! curl -fsS -o /dev/null "http://127.0.0.1:$port/"
}
