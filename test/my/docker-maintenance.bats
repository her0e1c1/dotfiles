#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  cd "$BATS_TEST_TMPDIR" || return
  export PATH="$PWD:$PATH"
  unset DOCKER_HOST DOCKER_CONTEXT
  cat >docker <<'SH'
#!/bin/bash
printf '%s\n' "$*" >>calls
case "$*" in
'context inspect --format {{.Name}} {{ (index .Endpoints "docker").Host }}')
  if [[ -e inspected && -n $changed ]]; then
    echo "$changed"
  else
    echo "${target-dev ssh://host}"
  fi
  touch inspected
  exit "${inspect_status:-0}" ;;
"system df") echo "Docker disk usage"; exit "${df_status:-0}" ;;
"container ls --all --no-trunc --format {{.ID}} {{.Names}} ({{.State}})" | \
"network ls --filter type=custom --no-trunc --format {{.ID}} {{json .Name}}" | \
"volume ls --format {{.Name}} ({{.Driver}})")
  cat "$1"
  if [[ $fail_list == "$1" ]]; then
    echo "failed to list $1" >&2
    exit 17
  fi ;;
"builder prune "*|"image prune "*|"network prune "*|"container rm "*|"network rm "*|"volume rm "*)
  printf '%s\n' "$*" >>changes
  if [[ $fail_change == "$1" ]]; then
    exit 19
  fi ;;
*) echo "unexpected docker $*" >&2; exit 99 ;;
esac
SH
  chmod +x docker
  printf '%s\n' 'c1 web (running)' 'c2 worker (exited)' >container
  echo 'n1 "project_default"' >network
  printf '%s\n' 'project_db (local)' 'v2 (local)' >volume
}

@test "usage shows docker system df and propagates its exit status" {
  run -0 "$my" d usage
  [[ $output == 'Docker disk usage' && $(<calls) == 'system df' ]]
  df_status=8 run -8 "$my" docker usage
}

@test "clean confirms before pruning only build cache, dangling images and unused networks" {
  run -0 "$my" d clean <<<n
  [[ $output == *"dev ssh://host"*"build cache"*"dangling images"*"unused custom networks"*"y/N"* ]]
  [[ ! -f changes ]]
  run -0 "$my" d clean <<<y
  diff -u - changes <<'EXPECTED'
builder prune --builder dev --all --force
image prune --force
network prune --force
EXPECTED
}

@test "purge previews every name, ID and Docker target and defaults to cancellation" {
  run -0 "$my" d purge </dev/null
  [[ $output == *"dev ssh://host"*"c1 web (running)"*"c2 worker (exited)"*"n1 "*"project_default"* ]]
  [[ $output == *"project_db"*"v2"*"named volumes"*"y/N"* ]]
  run -0 "$my" d purge <<<""
  run -0 "$my" d purge <<<yes
  [[ ! -f changes ]]
}

@test "purge deletes the previewed containers, custom networks and volumes in order" {
  run -0 "$my" docker purge <<<Y
  diff -u - changes <<'EXPECTED'
container rm --force -- c1 c2
network rm --force -- n1
volume rm --force -- project_db v2
EXPECTED
}

@test "purge skips empty lists and avoids prompting when nothing is left" {
  : >container
  : >network
  : >volume
  run -0 "$my" d purge <<<y
  [[ $output == *"No containers"* && $output != *'y/N'* && ! -f changes ]]
  echo 'orphan (local)' >volume
  run -0 "$my" d purge <<<y
  [[ $(<changes) == 'volume rm --force -- orphan' ]]
}

@test "purge does nothing if a list fails even after returning some output" {
  for kind in container network volume; do
    fail_list="$kind" run -17 "$my" d purge <<<y
    [[ $output == *"failed to list $kind"* && $output != *'y/N'* && ! -f changes ]]
  done
  echo 'broken' >>volume
  run -1 "$my" d purge <<<y
  [[ $output == *"invalid volume"* && ! -f changes ]]
}

@test "clean and purge refuse unknown targets and unwritable confirmations" {
  for action in clean purge; do
    inspect_status=5 run -1 "$my" d "$action" <<<y
    [[ $output == *"Docker context"* ]]
    target="" run -1 "$my" d "$action" <<<y
    run -1 bash -c '"$1" d "$2" 2</dev/null' _ "$my" "$action" <<<y
    [[ ! -f changes ]]
  done
}

@test "purge stops if the Docker endpoint changes after listing the targets" {
  changed='dev ssh://other' run -1 "$my" d purge <<<y
  [[ $output == *'Docker target changed from "dev ssh://host" to "dev ssh://other"' && ! -f changes ]]
}

@test "clean stops if the Docker context changes on the same endpoint" {
  changed='staging ssh://host' run -1 "$my" d clean <<<y
  [[ $output == *'Docker target changed from "dev ssh://host" to "staging ssh://host"' && ! -f changes ]]
}

@test "clean and purge stop at the first failed removal" {
  fail_change=builder run -19 "$my" d clean <<<y
  [[ $(<changes) == 'builder prune --builder dev --all --force' ]]
  : >changes
  fail_change=container run -19 "$my" d purge <<<y
  [[ $(<changes) == 'container rm --force -- c1 c2' ]]
}

@test "maintenance commands reject a query before invoking Docker" {
  for action in usage clean purge; do
    run -2 "$my" d "$action" shop <<<y
  done
  [[ ! -f calls ]]
}
