#!/usr/bin/env bash
# Runs trigger.sh against a gcloud stub, so no request reaches Google Cloud.
# Usage: bash dev/gcp/scripts/cloudbuild/trigger.test.sh
set -euo pipefail

script="$(cd "$(dirname "$0")" && pwd)/trigger.sh"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

mkdir "$work/bin"
# STUB_LOG_EXIT is the exit code of the log stream. STUB_STATUSES lists the status that each
# describe call prints, and the last one repeats. STUB_STATUSES=fail makes describe fail.
cat >"$work/bin/gcloud" <<'EOF'
#!/usr/bin/env bash
case "$*" in
"builds triggers run"*) echo build-123 ;;
"beta builds log build-123"*)
  echo "log line"
  exit "${STUB_LOG_EXIT:-0}"
  ;;
"builds describe build-123"*)
  read -ra statuses <<<"$STUB_STATUSES"
  calls=$(($(cat "$STUB_DIR/describe" 2>/dev/null || echo 0) + 1))
  echo "$calls" >"$STUB_DIR/describe"
  status="${statuses[calls - 1]:-${statuses[${#statuses[@]} - 1]}}"
  if [[ $status == fail ]]; then
    echo "ERROR: (gcloud.builds.describe) PERMISSION_DENIED" >&2
    exit 1
  fi
  echo "$status"
  ;;
*)
  echo "unexpected gcloud call: $*" >&2
  exit 99
  ;;
esac
EOF
# Adds up the requested seconds instead of sleeping, so the 60-minute limit runs in moments.
cat >"$work/bin/sleep" <<'EOF'
#!/usr/bin/env bash
echo $(($(cat "$STUB_DIR/slept" 2>/dev/null || echo 0) + $1)) >"$STUB_DIR/slept"
EOF
chmod +x "$work/bin/gcloud" "$work/bin/sleep"

failures=0

# run NAME LOG_EXIT STATUSES WANT_EXIT WANT_STDERR WANT_STDOUT
run() {
  local name="$1" log_exit="$2" statuses="$3" want_exit="$4" want_stderr="$5" want_stdout="$6"
  local dir="$work/$name" code=0
  mkdir "$dir"
  PATH="$work/bin:$PATH" STUB_DIR="$dir" STUB_LOG_EXIT="$log_exit" STUB_STATUSES="$statuses" \
    DEFAULT_LOCATION=asia-northeast1 \
    bash "$script" my-trigger >"$dir/stdout" 2>"$dir/stderr" || code=$?

  local problems=()
  [[ $code == "$want_exit" ]] || problems+=("exit $code, want $want_exit")
  if [[ -n $want_stderr ]]; then
    grep -qF -- "$want_stderr" "$dir/stderr" || problems+=("stderr lacks: $want_stderr")
  else
    [[ ! -s $dir/stderr ]] || problems+=("stderr is not empty")
  fi
  grep -qF -- "$want_stdout" "$dir/stdout" || problems+=("stdout lacks: $want_stdout")

  if ((${#problems[@]} == 0)); then
    echo "ok   $name"
  else
    echo "FAIL $name"
    printf '     %s\n' "${problems[@]}"
    sed 's/^/     stdout: /' "$dir/stdout"
    sed 's/^/     stderr: /' "$dir/stderr"
    failures=$((failures + 1))
  fi
}

run success 0 SUCCESS 0 "" "Build succeeded: build-123"
run failure 0 FAILURE 1 "Build finished with status=FAILURE: build-123" "Started build: build-123"
run log-fails-build-succeeds 47 SUCCESS 0 \
  "Warning: could not stream the logs of build build-123" "Build succeeded: build-123"
run log-fails-build-fails 47 FAILURE 1 \
  "Build finished with status=FAILURE: build-123" "Started build: build-123"
run log-fails-build-still-running 47 "QUEUED WORKING SUCCESS" 0 \
  "Warning: could not stream the logs of build build-123" "Build succeeded: build-123"
run log-fails-status-unavailable 47 fail 1 \
  "Could not get the status of build: build-123" "Started build: build-123"
run log-fails-build-never-ends 47 WORKING 1 \
  "Build still has status=WORKING after 60 minutes: build-123" "Started build: build-123"

slept="$(cat "$work/log-fails-build-never-ends/slept" 2>/dev/null || echo 0)"
if [[ $slept == 3600 ]]; then
  echo "ok   log-fails-build-never-ends waits 3600 seconds"
else
  echo "FAIL log-fails-build-never-ends waits $slept seconds, want 3600"
  failures=$((failures + 1))
fi

((failures == 0))
