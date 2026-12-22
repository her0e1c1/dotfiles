#!/usr/bin/env bash
# Run from gcp/. All gcloud calls use a local stub.
set -euo pipefail

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export DEFAULT_LOCATION=us-central1 CALLS="$tmp/calls"
export REAL_TIMEOUT
REAL_TIMEOUT=$(command -v timeout)
# Exercise the real timeout in one second instead of an hour.
cat >"$tmp/timeout" <<'EOF'
#!/usr/bin/env bash
set -eu
[[ "$3" == 60m ]]
exec "$REAL_TIMEOUT" "$1" "$2" 1s "${@:4}"
EOF
cat >"$tmp/gcloud" <<'EOF'
#!/usr/bin/env bash
set -eu
case "$*" in
  "builds triggers run example --region us-central1 "*) echo build-1 ;;
  "beta builds log build-1 --region us-central1 --stream")
    case "${LOG_MODE:-ok}" in
      error) exit 47 ;;
      stalled) echo stalled; exec sleep 10 ;;
      ok) echo "streaming logs" ;;
      *) exit 2 ;;
    esac ;;
  "builds describe build-1 --region us-central1 "*) echo "${BUILD_STATUS:-SUCCESS}" ;;
  "pubsub subscriptions create "*) echo "create $4" >"$CALLS"; exit "${CREATE_EXIT:-0}" ;;
  "pubsub subscriptions pull "*)
    echo "pull $4" >>"$CALLS"
    if [[ -n "${PULL_EXIT:-}" ]]; then exit "$PULL_EXIT"; fi
    kill -TERM "$PPID" ;;
  "pubsub subscriptions delete "*) echo "delete $4" >>"$CALLS"; exit "${DELETE_EXIT:-0}" ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 2 ;;
esac
EOF
chmod +x "$tmp/gcloud" "$tmp/timeout"
export PATH="$tmp:$PATH"

expect_exit() {
  local expected=$1 code=0
  shift
  "$@" >"$tmp/output" 2>&1 || code=$?
  if [[ "$code" != "$expected" ]]; then
    cat "$tmp/output" >&2
    echo "$* exited $code, expected $expected" >&2
    exit 1
  fi
}

trigger=(bash scripts/cloudbuild/trigger.sh example)
expect_exit 0 "${trigger[@]}"
grep -Fx 'streaming logs' "$tmp/output"
LOG_MODE=error expect_exit 0 "${trigger[@]}"
grep -F 'Warning: could not stream' "$tmp/output"
grep -Fx 'Build succeeded: build-1' "$tmp/output"
BUILD_STATUS=FAILURE expect_exit 1 "${trigger[@]}"
grep -F 'status=FAILURE' "$tmp/output"
LOG_MODE=stalled expect_exit 1 "${trigger[@]}"
grep -Fx 'Timed out after 60 minutes waiting for build: build-1' "$tmp/output"
BUILD_STATUS=WORKING expect_exit 1 "${trigger[@]}"
grep -Fx 'Timed out after 60 minutes waiting for build: build-1' "$tmp/output"

# Ctrl-C signals the whole foreground process group. Job control gives the script its own group.
set -m
LOG_MODE=stalled "${trigger[@]}" >"$tmp/output" 2>&1 &
set +m
until grep -Fxq stalled "$tmp/output"; do sleep 0.05; done
kill -INT -- "-$!"
code=0
wait "$!" || code=$?
if [[ "$code" != 130 ]]; then
  echo "Ctrl-C exited $code, expected 130" >&2
  exit 1
fi

listener=("$REAL_TIMEOUT" 5s bash scripts/pubsub/listen.sh projects/example/topics/events)
expect_exit 143 "${listener[@]}"
first=$(awk 'NR==1 {print $2}' "$CALLS")
[[ "$first" =~ ^listen-events-[a-f0-9]{32}$ ]]
[[ "$(<"$CALLS")" == "$(printf 'create %s\npull %s\ndelete %s' "$first" "$first" "$first")" ]]
PULL_EXIT=7 DELETE_EXIT=1 expect_exit 7 "${listener[@]}"
second=$(awk 'NR==1 {print $2}' "$CALLS")
[[ "$second" != "$first" ]]
grep -Fx "Warning: could not delete subscription $second" "$tmp/output"
CREATE_EXIT=3 expect_exit 3 "${listener[@]}"
[[ "$(<"$CALLS")" =~ ^create\ listen-events-[a-f0-9]{32}$ ]]
echo 'Pub/Sub cleaned up once on signal and never deleted a subscription it failed to create.'
