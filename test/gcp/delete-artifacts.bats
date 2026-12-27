#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export GCP_TARGET=dev CLOUDSDK_CORE_PROJECT=demo-project DELETE_ENABLED=ON
  export CALLS="$BATS_TEST_TMPDIR/calls" SCOPE="--project=demo-project --account=user@example.com --quiet"
  export REPOSITORIES=$'projects/demo-project/locations/us/repositories/builds\nprojects/123456789/locations/asia-northeast1/repositories/builds'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n' ;;
  "artifacts repositories list --location=all --verbosity=warning $SCOPE --format=get(name)")
    echo "Listing items under project demo-project" >&2
    if [[ ${PARTIAL:-} == yes ]]; then
      if [[ ${CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS:-} == never ]]; then
        echo "WARNING: Failed to list repositories for project demo-project in location us." >&2
      else
        echo '{"verbosity": "WARNING", "message": "Failed to list repositories"}' >&2
      fi
    fi
    echo "$REPOSITORIES"
    exit "${LIST_STATUS:-0}"
    ;;
  "artifacts repositories delete "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/artifacts.sh --execute"
}

@test "Artifact Registry previews all locations, including identical IDs in different locations" {
  run -0 bash delete/artifacts.sh
  [[ $output == *'Artifact Registry repositories: 2'*"$REPOSITORIES"*'stored artifacts'*'Dry run'* ]]
  [[ $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "one confirmation deletes each listed repository in its own location on a custom target" {
  GCP_TARGET=foo-dev run -0 execute <<<y
  [[ $output == *'Target: foo-dev   Project: demo-project   Account: user@example.com'* ]]
  [[ $output == *'2 Artifact Registry repositories'*'demo-project? [y/N]'* ]]
  diff -u - <(grep -F ' delete ' "$CALLS") <<EOF
artifacts repositories delete builds --location=us $SCOPE
artifacts repositories delete builds --location=asia-northeast1 $SCOPE
EOF
}

@test "an empty project skips confirmation and deletion" {
  REPOSITORIES='' run -0 execute </dev/null
  [[ $output == *'Artifact Registry repositories: 0'* && $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "a failed listing or a single invalid repository blocks the entire batch" {
  LIST_STATUS=3 run -3 execute <<<y
  [[ $output == *'Listing items under project demo-project'* ]]
  PARTIAL=yes run -1 execute <<<y
  [[ $output == *'Failed to list repositories'* && $output != *'[y/N]'* ]]
  for invalid in projects/other-project/locations/us/repositories/builds \
    projects/demo-project/locations//repositories/builds \
    projects/demo-project/locations/--quiet/repositories/builds \
    projects/demo-project/locations/us/packages/builds \
    projects/demo-project/locations/us/repositories/builds/extra; do
    REPOSITORIES="$REPOSITORIES"$'\n'"$invalid" run -1 execute <<<y
    [[ $output != *'[y/N]'* ]]
  done
  run ! grep -F ' delete ' "$CALLS"
}

@test "a failed repository deletion stops before the next location" {
  DELETE_STATUS=7 run -7 execute <<<y
  diff -u <(echo "artifacts repositories delete builds --location=us $SCOPE") <(grep -F ' delete ' "$CALLS")
}
