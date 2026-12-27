#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export CLOUDSDK_CORE_PROJECT=demo-project CALLS="$BATS_TEST_TMPDIR/calls" OWNER=123
  export GCP_TARGET=dev DELETE_ENABLED=ON
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  "storage buckets describe "*) echo "$OWNER" ;;
  "projects describe demo-project "*) echo 123 ;;
  "config get-value account") echo user@example.com ;;
  "storage rm "*) ;;
  "storage ls "* | "storage objects describe "*) echo listed-object; exit "${LIST_STATUS:-0}" ;;
  *) exit 64 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  local command
  printf -v command '%q ' bash delete/gcs.sh "$@" --execute
  in_prompted_terminal "$command"
}

@test "only ON permits a preview or deletion to contact Cloud Storage" {
  for value in '' OFF on true 1; do
    export DELETE_ENABLED=$value
    run -1 bash delete/gcs.sh object gs://my-bucket/key
    [[ $output == *'DELETE_ENABLED=ON'* ]]
    run -1 execute object gs://my-bucket/key <<<y
    [[ $output == *'DELETE_ENABLED=ON'* ]]
  done
  [[ ! -e $CALLS ]]
}

@test "each mode previews its own selection and deletes nothing" {
  while read -r mode uri listing; do
    : >"$CALLS"
    GCP_TARGET=prod run -0 bash delete/gcs.sh "$mode" "$uri"
    [[ $output == *listed-object*'Target: prod   Project: demo-project   Account: user@example.com'*'Dry run'* ]]
    grep -Fx "storage $listing" "$CALLS"
    run ! grep -F 'storage rm' "$CALLS"
  done <<'MODES'
object gs://my-bucket/tmp/a objects describe gs://my-bucket/tmp/a --format=value(storage_url)
prefix gs://my-bucket/tmp/ ls gs://my-bucket/tmp/**
bucket gs://my-bucket ls --all-versions --recursive gs://my-bucket
MODES
}

@test "each mode deletes its own selection after y" {
  while read -r mode uri removal; do
    run -0 execute "$mode" "$uri" <<<y
    [[ $output == *"Delete $mode $uri? [y/N]"* ]]
    [[ $(tail -n 1 "$CALLS") == "storage $removal" ]]
  done <<'MODES'
object gs://my-bucket/tmp/a rm gs://my-bucket/tmp/a
prefix gs://my-bucket/tmp/ rm gs://my-bucket/tmp/**
bucket gs://my-bucket/ rm --recursive gs://my-bucket/
MODES
}

@test "a URI that does not match the mode is refused before any request" {
  for path in '' / //tmp/ /tmp '/*/' '/tmp?/' '/[x]/'; do
    run -1 bash delete/gcs.sh prefix "gs://my-bucket$path"
  done
  for path in '' / /tmp/ '/tmp/*' '/tmp/a#12'; do
    run -1 bash delete/gcs.sh object "gs://my-bucket$path"
  done
  for path in // /tmp '*' '#10'; do
    run -1 bash delete/gcs.sh bucket "gs://my-bucket$path"
  done
  [[ ! -e $CALLS ]]
}

@test "only dev, stg and staging can execute" {
  for target in prod foo-dev; do
    GCP_TARGET=$target run -1 execute prefix gs://my-bucket/tmp/ </dev/null
    [[ $output == *'requires a target named dev, stg or staging'* ]]
  done
  [[ ! -e $CALLS ]]
  for target in dev stg staging; do
    GCP_TARGET=$target run -0 execute prefix gs://my-bucket/tmp/ <<<Y
  done
}

@test "a bucket of another project is refused before its objects are listed" {
  OWNER=124 run -1 execute prefix gs://my-bucket/tmp/ <<<y
  [[ $output == *'does not belong to project demo-project'* ]]
  run ! grep -E 'storage (ls|rm)' "$CALLS"
}

@test "a failed preview, a wrong confirmation or a pipe deletes nothing" {
  LIST_STATUS=1 run -1 execute prefix gs://my-bucket/tmp/ <<<y
  for answer in '' n N yes ' y' invalid; do
    run -1 execute prefix gs://my-bucket/tmp/ <<<"$answer"
    [[ $output == *'Cancelled. Nothing deleted.'* ]]
  done
  run -1 bash delete/gcs.sh prefix gs://my-bucket/tmp/ --execute <<<y
  [[ $output == *'interactive terminal'* ]]
  run ! grep -F 'storage rm' "$CALLS"
}
