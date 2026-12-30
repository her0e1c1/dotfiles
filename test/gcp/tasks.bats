#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$BATS_TEST_TMPDIR/home" PATH="$PWD/bin:$PATH" GCP_TARGET=dev
  mkdir -p "$HOME/.config/gcp" bin
  echo LOCATION=asia-northeast1-a >"$HOME/.config/gcp/dev.env"
  for stub in run.sh bin/docker; do
    printf '#!/bin/sh\necho %s\nprintf "%%s\\n" "$@"\n' "$stub" >"$stub"
    chmod +x "$stub"
  done
}

expect_lines() {
  diff -u - <(echo "$output")
}

@test "login signs in to the CLI and login --adc-only sets application default credentials" {
  run -0 --separate-stderr ./cli.sh login
  [[ -z $stderr ]]
  expect_lines <<'EOF'
run.sh
gcloud
auth
login
--no-launch-browser
EOF
  run -0 --separate-stderr ./cli.sh login --adc-only
  expect_lines <<'EOF'
run.sh
gcloud
auth
application-default
login
--no-launch-browser
EOF
}

@test "login --adc signs in to the CLI and then sets application default credentials" {
  run -0 --separate-stderr ./cli.sh login --adc
  expect_lines <<'EOF'
run.sh
gcloud
auth
login
--no-launch-browser
run.sh
gcloud
auth
application-default
login
--no-launch-browser
EOF
}

@test "login --adc stops when the CLI sign-in fails" {
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$2 $3"\nexit 3\n' >run.sh
  run -3 --separate-stderr ./cli.sh login --adc
  expect_lines <<<'auth login'
}

@test "dev opens Bash in the directory it is called from and returns its status" {
  mkdir "my work"
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s\\n" "$PWD" "$@"\nexit 3\n' >run.sh
  cd -P "my work"
  run -3 --separate-stderr ../cli.sh dev
  expect_lines <<EOF
$PWD
bash
EOF
}

expect_sql() {
  {
    printf '%s\n' bin/docker compose -p dev-gcp-dev --env-file "$HOME/.config/gcp/dev.env" -f compose.sql.yaml
    cat
  } | expect_lines
}

@test "sql adminer starts and queries the port with the same target and region" {
  cat >bin/docker <<'SH'
#!/bin/sh
printf '%s\n' "$LOCATION $*" >>calls
case $8 in
up) echo LOCATION=us-central1 >"$HOME/.config/gcp/dev.env" ;;
port) echo 127.0.0.1:12345 ;;
esac
SH
  run -0 --separate-stderr ./cli.sh sql adminer
  [[ $output == "Adminer: http://127.0.0.1:12345/" ]]
  prefix="asia-northeast1 compose -p dev-gcp-dev --env-file $HOME/.config/gcp/dev.env -f compose.sql.yaml"
  diff -u - calls <<EOF
$prefix up -d --wait --force-recreate adminer
$prefix port adminer 8080
EOF
}

@test "sql mysql-client selects the 8.0 client only with -8" {
  run -0 --separate-stderr ./cli.sh sql mysql-client
  expect_sql <<'EOF'
run
--rm
-q
mysql
EOF
  run -0 --separate-stderr ./cli.sh sql mysql-client -8
  expect_sql <<'EOF'
run
--rm
-q
mysql8
EOF
}

@test "sql upgrade-check passes each option to the check as one argument" {
  run -0 --separate-stderr ./cli.sh sql upgrade-check -- --target-version=8.4.0 'two words'
  expect_sql <<'EOF'
run
--rm
-q
mysql
bash
container/mysql.sh
upgrade-check
--target-version=8.4.0
two words
EOF
}

@test "sql backup forwards the location and description as separate arguments" {
  run -0 --separate-stderr ./cli.sh sql backup --description 'before release' --location asia
  expect_lines <<'EOF'
run.sh
bash
container/mysql.sh
backup
--description=before release
--location=asia
EOF
  run -0 --separate-stderr ./cli.sh sql backup
  expect_lines <<'EOF'
run.sh
bash
container/mysql.sh
backup
EOF
}

@test "resources requests a summary by default and forwards --all or --service" {
  run -0 --separate-stderr ./cli.sh resources
  expect_lines <<'EOF'
run.sh
container/resources.py
EOF
  run -0 --separate-stderr ./cli.sh resources --all
  expect_lines <<'EOF'
run.sh
container/resources.py
--all
EOF
  run -0 --separate-stderr ./cli.sh resources --service compute
  expect_lines <<'EOF'
run.sh
container/resources.py
--service=compute
EOF
}

@test "resources rejects an empty service before launching the container" {
  printf '#!/bin/sh\ntouch launched\n' >run.sh
  run -2 --separate-stderr ./cli.sh resources --service ''
  [[ -z $output ]]
  test ! -e launched
}

@test "resources requires a value for --service before launching the container" {
  run ! --separate-stderr ./cli.sh resources --service
  run ! grep -Fx run.sh <<<"$output"
}

@test "billing forwards each option to the query" {
  run -0 --separate-stderr ./cli.sh billing --month 2026-11 --limit 5
  expect_lines <<'EOF'
run.sh
bash
container/billing.sh
costs
--month=2026-11
--limit=5
EOF
  run -0 --separate-stderr ./cli.sh billing
  expect_lines <<'EOF'
run.sh
bash
container/billing.sh
costs
EOF
}

@test "pubsub listen passes one topic to its script" {
  run -0 --separate-stderr ./cli.sh pubsub listen projects/example/topics/events
  expect_lines <<'EOF'
run.sh
bash
container/pubsub.sh
projects/example/topics/events
EOF
}

@test "invalid arguments fail before launching a container" {
  for args in 'login --adc --adc-only' 'login --yes' 'pubsub listen' 'pubsub listen topic extra' \
    'sql down --force' 'sql backup --description' 'sql mysql-client -9' 'gke network --dryrun' 'gke auth --project other' \
    'resources --service --all' 'billing --month --limit' 'resources --all --service run' 'resources --unknown' 'billing --month' 'audit --since' 'audit --force'; do
    read -r -a words <<<"$args"
    run -2 --separate-stderr ./cli.sh "${words[@]}"
    [[ -z $output && $stderr == *Error:* ]] || return 1
  done
}

@test "upgrade-check keeps empty and shell-sensitive arguments literal" {
  run -0 --separate-stderr ./cli.sh sql upgrade-check -- '' "\$(touch injected)" '*' --help
  expect_sql <<'EOF'
run
--rm
-q
mysql
bash
container/mysql.sh
upgrade-check

$(touch injected)
*
--help
EOF
  test ! -e injected
}

@test "gke network passes the preview flag to the container" {
  run -0 --separate-stderr ./cli.sh gke network --dry-run
  expect_lines <<'EOF'
run.sh
bash
container/gke.sh
network
--dry-run
EOF
}

@test "upgrade-check requires -- before MySQL flags and forwards subsequent separators" {
  run -2 --separate-stderr ./cli.sh sql upgrade-check --target-version=8.4.0
  [[ -z $output ]]
  run -0 --separate-stderr ./cli.sh sql upgrade-check --help
  [[ $output == 'Usage: gcp sql upgrade-check'* ]]
  run -0 --separate-stderr ./cli.sh sql upgrade-check -- -hfoo -- --help 'two words'
  diff -u <(printf '%s\n' -hfoo -- --help 'two words') <(tail -4 <<<"$output")
  run -0 --separate-stderr ./cli.sh sql upgrade-check -- -- --help
  diff -u <(printf '%s\n' -- --help) <(tail -2 <<<"$output")
}

@test "backup accepts a literal option-like description" {
  run -0 --separate-stderr ./cli.sh sql backup --description --nightly --location=EU
  diff -u <(printf '%s\n' --description=--nightly --location=EU) <(tail -2 <<<"$output")
}

@test "backup rejects missing, empty and repeated values before starting a backup" {
  printf '#!/bin/sh\ntouch launched\n' >run.sh
  for flag in --description --location; do
    run -2 ./cli.sh sql backup "$flag"
    run -2 ./cli.sh sql backup "$flag" ''
    run -2 ./cli.sh sql backup "$flag" --help
    run -2 ./cli.sh sql backup "$flag=" "$flag" asia
    run -2 ./cli.sh sql backup "$flag" asia "$flag=eu"
  done
  run -2 ./cli.sh sql backup --description --location
  run -2 ./cli.sh sql backup --description --location EU
  test ! -e launched
}

@test "duplicate switches fail before any external command runs" {
  printf '#!/bin/sh\ntouch launched\n' >run.sh
  cp run.sh bin/docker
  run -2 ./cli.sh login --adc --adc
  run -2 ./cli.sh gke network --dry-run --dry-run
  run -2 ./cli.sh sql mysql-client -8 -8
  run -2 ./cli.sh resources --all --all
  run -2 ./cli.sh resources --service run --service compute
  test ! -e launched
}
