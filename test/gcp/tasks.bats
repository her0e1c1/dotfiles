#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  for stub in run.sh sql.sh; do
    printf '#!/bin/sh\necho %s\nprintf "%%s\\n" "$@"\n' "$stub" >"$stub"
    chmod +x "$stub"
  done
}

expect_lines() {
  diff -u - <(echo "$output")
}

@test "login signs in to the CLI and login_adc sets application default credentials" {
  run -0 --separate-stderr mise run login
  grep -F './run.sh gcloud auth login --no-launch-browser' <<<"$stderr"
  expect_lines <<'EOF'
run.sh
gcloud
auth
login
--no-launch-browser
EOF
  run -0 --separate-stderr mise run login_adc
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
  run -0 --separate-stderr mise run login --adc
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
  run -3 --separate-stderr mise run login --adc
  expect_lines <<<'auth login'
}

@test "dev opens Bash in the directory it is called from and returns its status" {
  mkdir "my work"
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s\\n" "$PWD" "$@"\nexit 3\n' >run.sh
  cd -P "my work"
  run -3 --separate-stderr mise -C .. run dev
  expect_lines <<EOF
$PWD
bash
EOF
}

@test "sql-mysql-client selects the 8.0 client only with -8" {
  run -0 --separate-stderr mise run sql-mysql-client
  expect_lines <<'EOF'
sql.sh
run
--rm
-q
mysql
EOF
  run -0 --separate-stderr mise run sql-mysql-client -8
  expect_lines <<'EOF'
sql.sh
run
--rm
-q
mysql8
EOF
}

@test "sql-upgrade-check passes each option to the check as one argument" {
  run -0 --separate-stderr mise run sql-upgrade-check --target-version=8.4.0 'two words'
  expect_lines <<'EOF'
sql.sh
run
--rm
-q
mysql
bash
scripts/mysql/check-for-server-upgrade.sh
--target-version=8.4.0
two words
EOF
}

@test "sql-backup passes its options to backup.sh in the only form it accepts" {
  run -0 --separate-stderr mise run sql-backup --description 'before release' --location asia
  expect_lines <<'EOF'
run.sh
bash
scripts/mysql/backup.sh
--description=before release
--location=asia
EOF
  run -0 --separate-stderr mise run sql-backup
  expect_lines <<'EOF'
run.sh
bash
scripts/mysql/backup.sh
EOF
}

@test "resources requests a summary by default and forwards --all or --service" {
  run -0 --separate-stderr mise run resources
  expect_lines <<'EOF'
run.sh
scripts/resources/inventory.py
EOF
  run -0 --separate-stderr mise run resources --all
  expect_lines <<'EOF'
run.sh
scripts/resources/inventory.py
--all
EOF
  run -0 --separate-stderr mise run resources --service compute
  expect_lines <<'EOF'
run.sh
scripts/resources/inventory.py
--service=compute
EOF
}

@test "resources forwards an explicitly empty service for validation" {
  run -0 --separate-stderr mise run resources --service ''
  expect_lines <<'EOF'
run.sh
scripts/resources/inventory.py
--service=
EOF
}

@test "resources requires a value for --service before launching the container" {
  run ! --separate-stderr mise run resources --service
  run ! grep -Fx run.sh <<<"$output"
}

@test "audit passes --since to the host picker and leaves the default to it" {
  mkdir -p scripts/audit
  cat >scripts/audit/choices.py <<'EOF'
import os
print("since=" + os.getenv("usage_since", "unset"))
EOF
  run -0 --separate-stderr mise run audit
  [[ $output == since=unset ]]
  run -0 --separate-stderr mise run audit --since 7d
  [[ $output == since=7d ]]
}

@test "billing passes its options to costs.sh in the only form it accepts" {
  run -0 --separate-stderr mise run billing --month 2026-11 --limit 5
  expect_lines <<'EOF'
run.sh
bash
scripts/billing/costs.sh
--month=2026-11
--limit=5
EOF
  run -0 --separate-stderr mise run billing
  expect_lines <<'EOF'
run.sh
bash
scripts/billing/costs.sh
EOF
}

@test "build-trigger and pubsub-listen pass the name to their script" {
  run -0 --separate-stderr mise run build-trigger 'my trigger'
  expect_lines <<'EOF'
run.sh
bash
scripts/cloudbuild/trigger.sh
my trigger
EOF
  run -0 --separate-stderr mise run pubsub-listen projects/example/topics/events
  expect_lines <<'EOF'
run.sh
bash
scripts/pubsub/listen.sh
projects/example/topics/events
EOF
}

@test "build-trigger passes substitutions to trigger.sh as one argument" {
  run -0 --separate-stderr mise run build-trigger example '--substitutions=_ENV=dev,_MESSAGE=two words'
  expect_lines <<'EOF'
run.sh
bash
scripts/cloudbuild/trigger.sh
example
_ENV=dev,_MESSAGE=two words
EOF
}

@test "build-trigger and pubsub-listen need a name" {
  for task in build-trigger pubsub-listen; do
    run ! --separate-stderr mise run "$task"
    run ! grep -Fx run.sh <<<"$output"
  done
}
