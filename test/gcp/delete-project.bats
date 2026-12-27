#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export CLOUDSDK_CORE_PROJECT=demo-project CALLS="$BATS_TEST_TMPDIR/calls"
  export GCP_TARGET=dev DELETE_ENABLED=ON
  export ACCOUNT=user@example.com DETAILS=$'demo-project\t123456789\tACTIVE\tDemo Project'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT" ;;
  'projects describe demo-project --account=user@example.com --format=value(projectId,projectNumber,lifecycleState,name)')
    echo "$DETAILS"
    exit "${DESCRIBE_STATUS:-0}"
    ;;
  'projects delete demo-project --account=user@example.com --quiet') exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/project.sh --execute"
}

@test "project checks the opt-in before looking up the active account or project" {
  unset DELETE_ENABLED
  run -1 bash delete/project.sh
  [[ $output == *'DELETE_ENABLED=ON'* ]]
  DELETE_ENABLED=OFF run -1 execute <<<$'demo-project\ny'
  [[ $output == *'DELETE_ENABLED=ON'* ]]
  [[ ! -e $CALLS ]]
}

@test "project previews the account and project details without prompting or deleting" {
  GCP_TARGET=prod run -0 bash delete/project.sh
  [[ $output == *'Target: prod   Account: user@example.com'* ]]
  [[ $output == *'Project ID: demo-project   Name: Demo Project   Number: 123456789   State: ACTIVE'* ]]
  [[ $output == *'Dry run. Nothing deleted.' ]]
  DETAILS=$'demo-project\t123456789\tACTIVE\t' run -0 bash delete/project.sh
  [[ $output == *'Name: (unnamed)'* ]]
  run ! grep -F 'projects delete' "$CALLS"
}

@test "project rejects disallowed targets, piped confirmation and invalid project IDs before any request" {
  for target in prod foo-dev; do
    GCP_TARGET=$target run -1 execute <<<$'demo-project\ny'
    [[ $output == *'requires a target named dev, stg or staging'* ]]
  done
  run -1 bash delete/project.sh --execute <<<$'demo-project\ny'
  [[ $output == *'interactive terminal'* ]]
  CLOUDSDK_CORE_PROJECT=123456789 run -1 execute <<<$'123456789\ny'
  [[ ! -e $CALLS ]]
}

@test "project stops before confirmation if the account or active project cannot be verified" {
  ACCOUNT='' run -1 execute <<<$'demo-project\ny'
  [[ $output == *'No active account'* ]]
  DESCRIBE_STATUS=3 run -3 execute <<<$'demo-project\ny'
  for details in '' $'other-project\t123\tACTIVE\tOther' $'demo-project\t123\tDELETE_REQUESTED\tDemo'; do
    DETAILS=$details run -1 execute <<<$'demo-project\ny'
    [[ $output != *'Type the project ID'* ]]
  done
  run ! grep -F 'projects delete' "$CALLS"
}

@test "only an exact project ID opens the final y/N prompt" {
  for id in '' dev 123456789 wrong-project 'demo-project ' ' demo-project' '*'; do
    run -1 execute <<<"$id"$'\ny'
    [[ $output == *'Project ID did not match'* && $output != *'[y/N]'* ]]
  done
  run ! grep -F 'projects delete' "$CALLS"
}

@test "project deletion defaults to no after the correct ID" {
  for answer in '' n N yes ' y'; do
    run -1 execute <<<$'demo-project\n'"$answer"
    [[ $output == *'Delete project demo-project? [y/N]'*'Cancelled. Nothing deleted.'* ]]
  done
  run ! grep -F 'projects delete' "$CALLS"
}

@test "project deletes once as the displayed account after both confirmations and propagates failures" {
  for target in dev stg staging; do
    : >"$CALLS"
    GCP_TARGET=$target run -0 execute <<<$'demo-project\ny'
    [[ $output == *'Project ID: demo-project'*'Type the project ID'*'Delete project demo-project? [y/N]'* ]]
    diff -u <(echo 'projects delete demo-project --account=user@example.com --quiet') <(grep 'projects delete' "$CALLS")
  done
  DELETE_STATUS=7 run -7 execute <<<$'demo-project\nY'
}
