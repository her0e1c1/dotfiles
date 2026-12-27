#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export GCP_TARGET=dev CLOUDSDK_CORE_PROJECT=demo-project DELETE_ENABLED=ON
  export CALLS="$BATS_TEST_TMPDIR/calls" ACCOUNT=user@example.com
  export SCOPE="--project=demo-project --account=$ACCOUNT --quiet"
  export PROJECT=$'demo-project\t123456789' LOCATIONS=$'global\nus\neurope-north1\nus-central1'
  export GLOBAL=$'projects/123456789/secrets/api-key\t"global-etag"'
  export REGIONAL=$'projects/demo-project/locations/us-central1/secrets/api-key\t"regional-etag"'
  export MULTI=$'projects/123456789/locations/eu/secrets/--flag\t"eu-etag"'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT"; exit 0 ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") echo "$PROJECT"; exit "${PROJECT_STATUS:-0}" ;;
esac
location=global
endpoint=https://secretmanager.googleapis.com/
for arg; do
  if [[ $arg == --location=* ]]; then
    location=${arg#*=}
    endpoint="https://secretmanager.$location.rep.googleapis.com/"
  fi
done
[[ $CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER == "$endpoint" ]] || exit 63
case "$*" in
  "secrets locations list $SCOPE --format=get(locationId)") echo "$LOCATIONS"; exit "${LOCATIONS_STATUS:-0}" ;;
  "secrets list $SCOPE --format=get(name,etag)") echo "$GLOBAL" ;;
  "secrets list $SCOPE --location=$location --format=get(name,etag)")
    case $location in
      ca | in | us) ;;
      eu) echo "$MULTI" ;;
      us-central1) echo "$REGIONAL"; exit "${LIST_STATUS:-0}" ;;
      *) exit 64 ;;
    esac
    ;;
  "secrets delete $SCOPE "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 65 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/secretmanager.sh --execute"
}

@test "Secret Manager lists each supported location once without accessing values" {
  GCP_TARGET=prod run -0 bash delete/secretmanager.sh
  [[ $output == *'Target: prod   Project: demo-project   Account: user@example.com'* ]]
  [[ $output == *'Secret Manager secrets: 3'*'locations/eu/secrets/--flag'*'projects/123456789/secrets/api-key'* ]]
  [[ $output == *'locations/us-central1/secrets/api-key'*'all of its versions'*'Dry run'* ]]
  [[ $output != *etag* && $output != *'[y/N]'* ]]
  [[ $(grep -c '^secrets list ' "$CALLS") == 6 ]]
  run ! grep -E ' delete |versions access' "$CALLS"
}

@test "one confirmation deletes only the listed secrets using the original locations and ETags" {
  GCP_TARGET=staging run -0 execute <<<Y
  [[ $output == *'will not be restored'*'3 Secret Manager secrets and all their versions in demo-project? [y/N]'* ]]
  [[ $output != *'Type the project ID'* ]]
  diff -u - <(grep ' delete ' "$CALLS") <<EOF
secrets delete $SCOPE --location=eu --etag="eu-etag" -- --flag
secrets delete $SCOPE --etag="global-etag" -- api-key
secrets delete $SCOPE --location=us-central1 --etag="regional-etag" -- api-key
EOF
}

@test "no secrets means no confirmation and no deletion" {
  MULTI='' GLOBAL='' REGIONAL='' run -0 execute </dev/null
  [[ $output == *'Nothing to delete.'* && $output != *'[y/N]'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "a failed or invalid location or secret listing prevents even partial deletion" {
  LOCATIONS_STATUS=3 run -3 execute <<<y
  LOCATIONS='' run -1 execute <<<y
  LOCATIONS='a.example.com' run -1 execute <<<y
  LIST_STATUS=4 run -4 execute <<<y
  for invalid in projects/987654321/secrets/api-key projects/other-project/secrets/api-key \
    projects/demo-project/locations/us-central1/secrets/api-key projects/demo-project/secrets/api-key/versions/1; do
    GLOBAL="$invalid"$'\t"tag"' run -1 execute <<<y
    [[ $output != *'[y/N]'* ]]
  done
  REGIONAL="$GLOBAL" run -1 execute <<<y
  REGIONAL=${REGIONAL%$'\t'*} run -1 execute <<<y
  [[ $output == *ETag* && $output != *'[y/N]'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "a failed delete stops the batch and preserves its error code" {
  DELETE_STATUS=7 run -7 execute <<<y
  [[ $(grep -c ' delete ' "$CALLS") == 1 ]]
}

@test "bulk deletion verifies opt-in, target, terminal and identity before listing" {
  for task in artifacts pubsub secretmanager; do
    DELETE_ENABLED=OFF run -1 bash "delete/$task.sh"
    GCP_TARGET=prod run -1 bash "delete/$task.sh" --execute
    [[ $output == *'requires a target named dev, stg or staging'* ]]
    run -1 bash "delete/$task.sh" --execute <<<y
    [[ $output == *'interactive terminal'* ]]
    CLOUDSDK_CORE_PROJECT=123456789 run -1 bash "delete/$task.sh"
  done
  [[ ! -e $CALLS ]]
  ACCOUNT='' run -1 execute <<<y
  PROJECT_STATUS=6 run -6 execute <<<y
  PROJECT=$'other-project\t123456789' run -1 execute <<<y
  PROJECT=$'demo-project\tnot-a-number' run -1 execute <<<y
  run ! grep -F 'secrets ' "$CALLS"
}

@test "only y or Y approves a bulk deletion" {
  for answer in '' n ' y' yes demo-project; do
    GCP_TARGET=stg run -1 execute <<<"$answer"
    [[ $output == *'[y/N]'*'Cancelled. Nothing deleted.'* ]]
  done
  run ! grep ' delete ' "$CALLS"
}

@test "an approval typed before the prompt is discarded" {
  run -1 timeout 5s script -qec "bash delete/secretmanager.sh --execute" /dev/null < <(
    echo y
    sleep 3
    echo
  )
  [[ $output == *'Cancelled. Nothing deleted.'* ]]
  run ! grep ' delete ' "$CALLS"
}
