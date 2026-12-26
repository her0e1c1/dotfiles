#!/usr/bin/env bats

# Test the scripts that stream build logs and Pub/Sub messages. All gcloud calls use a local stub.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  # Keep the sign-in out of reach even if a script misses the stub.
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/gcloud-config"
  export DEFAULT_LOCATION=us-central1 CALLS="$BATS_TEST_TMPDIR/calls"
  export REAL_TIMEOUT
  REAL_TIMEOUT=$(command -v timeout)
  # Exercise the real timeout in one second instead of an hour.
  cat >"$BATS_TEST_TMPDIR/timeout" <<'EOF'
#!/usr/bin/env bash
set -eu
[[ "$3" == 60m ]]
exec "$REAL_TIMEOUT" "$1" "$2" 1s "${@:4}"
EOF
  # The timeout leaves the stalled gcloud running. It closes the output, so bats does not wait for it.
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
set -eu
case "$*" in
  "builds triggers run example --region us-central1 "*) echo build-1 ;;
  "beta builds log build-1 --region us-central1 --stream")
    case "${LOG_MODE:-ok}" in
      error) exit 47 ;;
      stalled) echo stalled; exec sleep 10 >/dev/null 2>&1 3>&- ;;
      ok) echo "streaming logs" ;;
      *) exit 2 ;;
    esac ;;
  "builds describe build-1 --region us-central1 "*) echo "${BUILD_STATUS:-SUCCESS}" ;;
  # The subscription must expire by itself, in case the listener cannot delete it.
  "pubsub subscriptions create "*" --expiration-period=1d --message-retention-duration=10m") echo "create $4" >"$CALLS"; exit "${CREATE_EXIT:-0}" ;;
  "pubsub subscriptions pull "*)
    echo "pull $4" >>"$CALLS"
    if [[ -n "${PULL_EXIT:-}" ]]; then exit "$PULL_EXIT"; fi
    # Like the real command, print the decoded bodies. Deliver them once.
    if [[ -n "${MESSAGES:-}" && $(grep -c '^pull ' "$CALLS") == 1 ]]; then printf '%s\n' "$MESSAGES"; exit; fi
    kill -TERM "$PPID" ;;
  "pubsub subscriptions delete "*) echo "delete $4" >>"$CALLS"; exit "${DELETE_EXIT:-0}" ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 2 ;;
esac
EOF
  chmod +x "$BATS_TEST_TMPDIR/gcloud" "$BATS_TEST_TMPDIR/timeout"
  export PATH="$BATS_TEST_TMPDIR:$PATH"

  trigger=(bash scripts/cloudbuild/trigger.sh example)
  listener=("$REAL_TIMEOUT" 5s bash scripts/pubsub/listen.sh projects/example/topics/events)
}

# Prints the subscription that the last listener created.
subscription() {
  awk 'NR==1 {print $2}' "$CALLS"
}

@test "trigger streams the logs of a successful build" {
  run -0 "${trigger[@]}"
  grep -Fx 'streaming logs' <<<"$output"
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
  # Ctrl-C signals the whole foreground process group. Job control gives the script its own group.
  set -m
  LOG_MODE=stalled "${trigger[@]}" >"$BATS_TEST_TMPDIR/output" 2>&1 &
  set +m
  until grep -Fxq stalled "$BATS_TEST_TMPDIR/output"; do
    # Fail instead of waiting forever if the script ends before it streams.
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
  # abcd is also valid base64, and a message can span lines.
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
