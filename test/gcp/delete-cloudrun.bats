#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export GCP_TARGET=dev CLOUDSDK_CORE_PROJECT=demo-project DELETE_ENABLED=ON
  export CLOUDSDK_RUN_NAMESPACE=other-project CLOUDSDK_RUN_PLATFORM=gke
  export CALLS="$BATS_TEST_TMPDIR/calls" SCOPE="--project=demo-project --account=user@example.com --quiet"
  export MULTI='123456789|edge|us-central1,europe-west1'
  export SERVICES='123456789|edge|global|parent-id
123456789|edge|us-central1|parent-id
123456789|edge|europe-west1|parent-id
123456789|edge|asia-east1|
demo-project|web|us-central1|
123456789|web|asia-east1|'
  export JOBS=$'123456789|edge|us-central1\ndemo-project|batch|us-west1'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com; exit 0 ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n'; exit 0 ;;
esac
[[ $CLOUDSDK_RUN_PLATFORM == managed && $CLOUDSDK_RUN_NAMESPACE == demo-project ]] || exit 63
if [[ $3 == list ]]; then
  [[ $CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS == never ]] || exit 64
  if [[ ${PARTIAL:-} == "$2" ]]; then
    echo 'WARNING: The following Cloud Run regions did not respond: us-west1. List results may be incomplete.' >&2
  fi
  prefix="--verbosity=warning $SCOPE --format=get[separator=\"|\"](metadata.namespace,metadata.name,"
  case "$*" in
    "run multi-region-services list ${prefix}"'metadata.annotations."run.googleapis.com/regions")') echo "$MULTI" ;;
    "run services list ${prefix}"'region,metadata.labels."run.googleapis.com/multi-region-id")') echo "$SERVICES" ;;
    "run jobs list ${prefix}region)") echo "$JOBS" ;;
    *) exit 65 ;;
  esac
  [[ ${FAIL_LIST:-} != "$2" ]] || exit 4
elif [[ $3 == delete ]]; then
  [[ ${FAIL_DELETE:-} != "$2" ]] || exit 7
else
  exit 66
fi
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/cloudrun.sh --execute"
}

@test "Cloud Run previews services and jobs by region and counts a multi-region service once" {
  run -0 bash delete/cloudrun.sh
  [[ $output == *'Target: dev   Project: demo-project   Account: user@example.com'* ]]
  [[ $output == *'Cloud Run services: 4'*'us-central1,europe-west1/edge (multi-region)'*'asia-east1/edge'*'us-central1/web'*'asia-east1/web'* ]]
  [[ $output == *'Cloud Run jobs: 2'*'us-central1/edge'*'us-west1/batch'* ]]
  [[ $output == *'all revisions'*'running executions'*'Dry run'* && $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "one approval deletes the parent and independent services before the jobs under the selected project" {
  GCP_TARGET=foo-dev run -0 execute <<<Y
  [[ $output == *'4 Cloud Run services and 2 jobs in demo-project? [y/N]'* ]]
  diff -u - <(grep -F ' delete ' "$CALLS") <<EOF
run multi-region-services delete edge $SCOPE
run services delete edge --region=asia-east1 $SCOPE
run services delete web --region=us-central1 $SCOPE
run services delete web --region=asia-east1 $SCOPE
run jobs delete edge --region=us-central1 $SCOPE
run jobs delete batch --region=us-west1 $SCOPE
EOF
}

@test "Cloud Run skips an empty project and respects cancellation" {
  MULTI='' SERVICES='' JOBS='' run -0 execute </dev/null
  [[ $output == *'Nothing to delete.'* && $output != *'[y/N]'* ]]
  run -1 execute <<<n
  [[ $output == *'Cancelled. Nothing deleted.'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "a project with only jobs needs no default region" {
  MULTI='' SERVICES='' JOBS='123456789|batch|europe-west12' run -0 execute <<<y
  diff -u <(echo "run jobs delete batch --region=europe-west12 $SCOPE") <(grep -F ' delete ' "$CALLS")
}

@test "failed or partial Cloud Run listings prevent every deletion even when some rows were returned" {
  for kind in multi-region-services services jobs; do
    FAIL_LIST="$kind" run -4 execute <<<y
    [[ $output != *'[y/N]'* ]]
    PARTIAL="$kind" run -1 execute <<<y
    [[ $output == *'regions did not respond'* && $output != *'[y/N]'* ]]
  done
  run ! grep -F ' delete ' "$CALLS"
}

@test "foreign, malformed or unaccounted Cloud Run resources stop the batch before confirmation" {
  for invalid in 'other-project|web|us-west1' '987654321|web|us-west1' '123456789|--help|asia-east1' \
    '123456789|a/b|asia-east1' '123456789|web|' '123456789|web|--quiet' '123456789|web|us-east1|unknown-parent' \
    '123456789|abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwx|us-west1'; do
    SERVICES="$SERVICES"$'\n'"$invalid" run -1 execute <<<y
    [[ $output != *'[y/N]'* ]]
  done
  MULTI='123456789|edge|us-central1,' run -1 execute <<<y
  JOBS='other-project|batch|us-central1' run -1 execute <<<y
  [[ $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "duplicate Cloud Run targets cannot trigger a second deletion" {
  MULTI="$MULTI"$'\n123456789|edge|asia-east1' run -1 execute <<<y
  [[ $output == *'Duplicate Cloud Run resource'* ]]
  JOBS="$JOBS"$'\n123456789|batch|us-west1' run -1 execute <<<y
  [[ $output == *'Duplicate Cloud Run resource'* && $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "Cloud Run stops on the first failed delete and returns its status" {
  FAIL_DELETE=services run -7 execute <<<y
  diff -u - <(grep -F ' delete ' "$CALLS") <<EOF
run multi-region-services delete edge $SCOPE
run services delete edge --region=asia-east1 $SCOPE
EOF
}
