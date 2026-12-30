#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/gcloud-config"
  export LOCATION=us-central1 CALLS="$BATS_TEST_TMPDIR/calls"
  export REAL_TIMEOUT
  REAL_TIMEOUT=$(command -v timeout)
  cat >"$BATS_TEST_TMPDIR/timeout" <<'EOF'
#!/usr/bin/env bash
set -eu
[[ "$3" == 60m ]]
exec "$REAL_TIMEOUT" "$1" "$2" 1s "${@:4}"
EOF
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
set -eu
case "$*" in
  "builds triggers run deploy --project=demo-project --region=us-central1 "*)
    printf '%s\n' "$@" >"$CALLS"
    echo "${BUILD_ID-build-1}"
    exit "${RUN_EXIT:-0}" ;;
  "builds triggers run example --region us-central1 "*)
    printf '%s\n' "$@" >"$CALLS"
    echo build-1 ;;
  "beta builds log build-1 --region us-central1 --stream")
    case "${LOG_MODE:-ok}" in
      error) exit 47 ;;
      stalled) echo stalled; exec sleep 10 >/dev/null 2>&1 3>&- ;;
      ok) echo "streaming logs" ;;
      *) exit 2 ;;
    esac ;;
  "builds describe build-1 --region us-central1 "*) echo "${BUILD_STATUS:-SUCCESS}" ;;
  "pubsub subscriptions create "*" --expiration-period=1d --message-retention-duration=10m") echo "create $4" >"$CALLS"; exit "${CREATE_EXIT:-0}" ;;
  "pubsub subscriptions pull "*)
    echo "pull $4" >>"$CALLS"
    if [[ -n "${PULL_EXIT:-}" ]]; then exit "$PULL_EXIT"; fi
    if [[ -n "${MESSAGES:-}" && $(grep -c '^pull ' "$CALLS") == 1 ]]; then printf '%s\n' "$MESSAGES"; exit; fi
    kill -TERM "$PPID" ;;
  "pubsub subscriptions delete "*) echo "delete $4" >>"$CALLS"; exit "${DELETE_EXIT:-0}" ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 2 ;;
esac
EOF
  chmod +x "$BATS_TEST_TMPDIR/gcloud" "$BATS_TEST_TMPDIR/timeout"
  export PATH="$BATS_TEST_TMPDIR:$PATH"

  trigger=(bash scripts/cloudbuild/trigger.sh example)
  export CLOUDSDK_CORE_PROJECT=demo-project
  trigger_run=(bash scripts/cloudbuild/run.sh deploy --project=demo-project --region=us-central1 --quiet)
  listener=("$REAL_TIMEOUT" 5s bash scripts/pubsub/listen.sh projects/example/topics/events)
}

subscription() {
  awk 'NR==1 {print $2}' "$CALLS"
}

@test "trigger run forwards the revision and substitutions, streams logs and reports the build result" {
  run -0 "${trigger_run[@]}" --branch=feature/one '--substitutions=_MESSAGE=two words,_ENV=dev'
  grep -Fx 'streaming logs' <<<"$output"
  grep -Fx 'Build succeeded: build-1' <<<"$output"
  diff -u - "$CALLS" <<'EOF'
builds
triggers
run
deploy
--project=demo-project
--region=us-central1
--quiet
--branch=feature/one
--substitutions=_MESSAGE=two words,_ENV=dev
--format=value(metadata.build.id)
EOF
  BUILD_STATUS=FAILURE LOG_MODE=error run -1 "${trigger_run[@]}"
  grep -F 'status=FAILURE' <<<"$output"
}

@test "both trigger commands run, stream and check status in the region of a zonal target" {
  export LOCATION=us-central1-c
  run -0 "${trigger_run[@]}"
  grep -Fx 'streaming logs' <<<"$output"
  grep -Fx 'Build succeeded: build-1' <<<"$output"
  run -0 "${trigger[@]}"
  grep -Fx 'streaming logs' <<<"$output"
  grep -Fx 'Build succeeded: build-1' <<<"$output"
}

@test "trigger run stops before launch if the target project or region changed during selection" {
  CLOUDSDK_CORE_PROJECT=other-project run -1 "${trigger_run[@]}"
  LOCATION=global run -1 "${trigger_run[@]}"
  test ! -e "$CALLS"
}

@test "trigger run handles launch failures, missing build IDs and timeout" {
  RUN_EXIT=7 run -7 "${trigger_run[@]}"
  [[ $output != *'Started build'* ]]
  BUILD_ID='' run -1 "${trigger_run[@]}"
  grep -F 'no build ID' <<<"$output"
  LOG_MODE=stalled run -124 "${trigger_run[@]}"
  grep -F 'Timed out after 60 minutes' <<<"$output"
}

@test "trigger streams the logs of a successful build" {
  run -0 "${trigger[@]}"
  grep -Fx 'streaming logs' <<<"$output"
  run ! grep -F -- '--substitutions' "$CALLS"
}

@test "trigger passes substitutions unchanged as one gcloud argument and waits for the build" {
  run -0 "${trigger[@]}" '_ENV=dev,_MESSAGE=two words'
  grep -Fx 'Build succeeded: build-1' <<<"$output"
  diff -u - "$CALLS" <<'EOF'
builds
triggers
run
example
--region
us-central1
--substitutions=_ENV=dev,_MESSAGE=two words
--format=value(metadata.build.id)
EOF
}

@test "trigger reports a successful build even when its logs cannot be streamed" {
  LOG_MODE=error run -0 "${trigger[@]}"
  grep -F 'Warning: could not stream' <<<"$output"
  grep -Fx 'Build succeeded: build-1' <<<"$output"
}

@test "trigger fails when the build fails" {
  BUILD_STATUS=FAILURE run -1 "${trigger[@]}"
  grep -F 'status=FAILURE' <<<"$output"
}

@test "trigger times out when the log stream stalls" {
  LOG_MODE=stalled run -1 "${trigger[@]}"
  grep -Fx 'Timed out after 60 minutes waiting for build: build-1' <<<"$output"
}

@test "trigger times out when the build does not finish" {
  BUILD_STATUS=WORKING run -1 "${trigger[@]}"
  grep -Fx 'Timed out after 60 minutes waiting for build: build-1' <<<"$output"
}

@test "Ctrl-C stops trigger while it streams the logs" {
  set -m
  LOG_MODE=stalled "${trigger[@]}" >"$BATS_TEST_TMPDIR/output" 2>&1 &
  set +m
  until grep -Fxq stalled "$BATS_TEST_TMPDIR/output"; do
    kill -0 "$!"
    sleep 0.05
  done
  kill -INT -- "-$!"
  code=0
  wait "$!" || code=$?
  [[ $code == 130 ]]
}

@test "a stopped listener deletes its subscription once" {
  run -143 "${listener[@]}"
  name=$(subscription)
  [[ $name =~ ^listen-events-[a-f0-9]{32}$ ]]
  diff -u - "$CALLS" <<EOF
create $name
pull $name
delete $name
EOF
}

@test "a listener prints each message as it was published and polls again" {
  export MESSAGES=$'{"id":1}\nabcd\n日本語\n  first line \\n\nsecond line'
  run -143 "${listener[@]}"
  diff -u - <(echo "$output") <<<"$MESSAGES"
  [[ $(grep -c '^pull ' "$CALLS") == 2 ]]
}

@test "each listener creates its own subscription" {
  run -143 "${listener[@]}"
  first=$(subscription)
  run -143 "${listener[@]}"
  [[ $(subscription) != "$first" ]]
}

@test "a listener keeps the exit code of a failed pull and warns when it cannot delete the subscription" {
  PULL_EXIT=7 DELETE_EXIT=1 run -7 "${listener[@]}"
  grep -Fx "Warning: could not delete subscription $(subscription)" <<<"$output"
}

@test "a listener never deletes a subscription that it failed to create" {
  CREATE_EXIT=3 run -3 "${listener[@]}"
  [[ $(<"$CALLS") =~ ^create\ listen-events-[a-f0-9]{32}$ ]]
}
