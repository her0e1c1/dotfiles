#!/usr/bin/env bash
# Tests listen.sh against a gcloud stub, so no GCP resources are created or deleted.
set -euo pipefail

listen="$(cd "$(dirname "$0")" && pwd)/listen.sh"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

mkdir "$work/bin"
cat >"$work/bin/gcloud" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$3" >>"$GCLOUD_LOG"
if [[ $3 == create && -n ${GCLOUD_CREATE_FAILS:-} ]]; then
  exit 1
fi
EOF
chmod +x "$work/bin/gcloud"

export PATH="$work/bin:$PATH" PUBSUB_SUBSCRIPTION=test-sub PUBSUB_TOPIC=test-topic
failures=0

fail() {
  printf 'FAIL: %s\n' "$1"
  failures=$((failures + 1))
}

calls() {
  paste -sd ' ' "$GCLOUD_LOG"
}

# A failed create must not pull or delete the subscription that already has the name.
export GCLOUD_LOG="$work/create-fails.log" GCLOUD_CREATE_FAILS=1
if "$listen" >/dev/null 2>&1; then
  fail "create fails: listen.sh exited 0"
fi
if [[ $(calls) != create ]]; then
  fail "create fails: gcloud calls were '$(calls)', want 'create'"
fi
unset GCLOUD_CREATE_FAILS

# Job control keeps SIGINT deliverable to the background listener.
set -m
for signal in INT TERM; do
  export GCLOUD_LOG="$work/$signal.log"
  "$listen" >/dev/null 2>&1 &
  pid=$!
  until grep -qx pull "$GCLOUD_LOG" 2>/dev/null; do
    sleep 0.1
  done
  kill "-$signal" "$pid"
  for _ in {1..30}; do
    kill -0 "$pid" 2>/dev/null || break
    sleep 0.1
  done
  if kill -0 "$pid" 2>/dev/null; then
    fail "SIG$signal: listen.sh kept running"
    kill -KILL "$pid"
  fi
  wait "$pid" 2>/dev/null || true
  if ! [[ $(calls) =~ ^create( pull)+\ delete$ ]]; then
    fail "SIG$signal: gcloud calls were '$(calls)', want 'create', pulls, then one 'delete'"
  fi
done

if ((failures > 0)); then
  exit 1
fi
echo PASS
