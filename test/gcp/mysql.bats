#!/usr/bin/env bats

# Test the Cloud SQL backup and upgrade check scripts and the client with stubs.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  # Keep the sign-in out of reach even if a script misses the stub.
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/gcloud-config"
  export PATH="$BATS_TEST_TMPDIR:$PATH" CALLS="$BATS_TEST_TMPDIR/calls"
  export CLOUDSDK_CORE_PROJECT=sample-project INSTANCE_NAME=source
  touch "$CALLS"

  # Log argument boundaries so a description with spaces must stay one argument.
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
set -eu
IFS='|'
echo "$*" >>"$CALLS"
case "$2 $3" in
  "backups create") echo "${OPERATION_ID-op-1}"; exit "${CREATE_EXIT:-0}" ;;
  "operations wait") exit "${WAIT_EXIT:-0}" ;;
  "operations describe") echo RUNNING ;;
  *) exit 1 ;;
esac
EOF
  cat >"$BATS_TEST_TMPDIR/mysqlsh" <<'EOF'
#!/usr/bin/env bash
set -eu
IFS= read -r password
[[ "$password" == "$MYSQL_PWD" ]]
echo "upgrade check: $*"
exit "${MYSQLSH_EXIT:-0}"
EOF
  chmod +x "$BATS_TEST_TMPDIR/gcloud" "$BATS_TEST_TMPDIR/mysqlsh"

  export MYSQL_USER=test MYSQL_PWD='test password' MYSQL_HOST=proxy-sql MYSQL_PORT=3306
  export OUTPUT_FILE="$BATS_TEST_TMPDIR/upgrade check.txt"
  echo previous >"$OUTPUT_FILE"
}

@test "backup starts in the background and waits for its operation" {
  run -0 --separate-stderr bash scripts/mysql/backup.sh '--description=pre release' --location=asia
  [[ $stderr == *sample-project/source* ]]
  diff -u - "$CALLS" <<'EOF'
sql|backups|create|--project=sample-project|--instance=source|--async|--format=value(name)|--description=pre release|--location=asia
sql|operations|wait|op-1|--project=sample-project|--timeout=3600
EOF
}

@test "backup stops when the create request fails" {
  CREATE_EXIT=1 run ! bash scripts/mysql/backup.sh
  [[ $(wc -l <"$CALLS") -eq 1 ]]
}

@test "backup stops when the create request returns no operation ID" {
  OPERATION_ID='' run ! bash scripts/mysql/backup.sh
  [[ $output == *'No operation ID'* ]]
  [[ $(wc -l <"$CALLS") -eq 1 ]]
}

@test "backup reports the operation status when the wait fails" {
  WAIT_EXIT=1 run ! bash scripts/mysql/backup.sh
  grep -Fx 'sql|operations|describe|op-1|--project=sample-project|--format=value(status)' "$CALLS"
  [[ $output == *RUNNING* ]]
}

# Bad input must stop before the first cloud request.

@test "backup rejects a missing project and options that change the project or format" {
  CLOUDSDK_CORE_PROJECT='' run ! bash scripts/mysql/backup.sh
  run ! bash scripts/mysql/backup.sh --project=another
  run ! bash scripts/mysql/backup.sh --format=json
  [[ ! -s $CALLS ]]
}

@test "a failed upgrade check keeps the previous report" {
  MYSQLSH_EXIT=1 run ! bash scripts/mysql/check-for-server-upgrade.sh
  grep -Fx previous "$OUTPUT_FILE"
}

@test "the upgrade check prints its report and saves the same text" {
  bash scripts/mysql/check-for-server-upgrade.sh --target-version=8.4.0 >"$BATS_TEST_TMPDIR/out"
  grep -F 'check-for-server-upgrade --target-version=8.4.0' "$OUTPUT_FILE"
  diff -u "$BATS_TEST_TMPDIR/out" "$OUTPUT_FILE"
}

@test "the upgrade check names a missing login before it creates anything" {
  for key in MYSQL_USER MYSQL_PWD; do
    # A directory that does not exist makes the check fail differently if it creates the report first.
    run ! env "$key=" OUTPUT_FILE="$BATS_TEST_TMPDIR/missing/report" bash scripts/mysql/check-for-server-upgrade.sh
    grep -F "$key is required" <<<"$output"
  done
}

@test "the client names a missing login and needs no database" {
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$*" >>"$CALLS"\n' >"$BATS_TEST_TMPDIR/mysql"
  chmod +x "$BATS_TEST_TMPDIR/mysql"
  for key in MYSQL_USER MYSQL_PWD; do
    run ! env "$key=" bash scripts/mysql/client.sh
    grep -F "$key is required" <<<"$output"
  done
  env -u MYSQL_DATABASE bash scripts/mysql/client.sh
  # The failed runs never reached the server.
  diff -u - "$CALLS" <<<'--protocol=TCP -h proxy-sql -P 3306 -u test'
}
