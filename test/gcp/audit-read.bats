#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export PATH="$BATS_TEST_TMPDIR:$PATH" CLOUDSDK_CORE_PROJECT=sample-project
  export CALLS="$BATS_TEST_TMPDIR/calls" LOGS="$BATS_TEST_TMPDIR/logs"
  echo '[]' >"$LOGS"
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" >"$CALLS"
cat "$LOGS"
if [[ -n $FAILURE ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
EOF
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  reader=(scripts/audit/read.py --until=1767225600 --limit=1000)
  python=/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
}

@test "audit reads only the selected project's Admin Activity in a fixed window and requests one extra entry" {
  run -0 --separate-stderr "${reader[@]}" --since=24h
  [[ $output == '{"project":"sample-project","more":false,"entries":[]}' ]]
  diff -u - <(grep -v '^--format=' "$CALLS") <<'EOF'
logging
read
logName="projects/sample-project/logs/cloudaudit.googleapis.com%2Factivity" AND timestamp>="2025-12-31T00:00:00+00:00" AND timestamp<"2026-01-01T00:00:00+00:00"
--project=sample-project
--order=desc
--limit=1001
--quiet
EOF
  grep -F -- '--format=json(' "$CALLS"
  run -0 "${reader[@]}" --since=30m
  grep -F 'timestamp>="2025-12-31T23:30:00+00:00"' "$CALLS"
  run -0 "${reader[@]}" --since=7d
  grep -F 'timestamp>="2025-12-25T00:00:00+00:00"' "$CALLS"
}

@test "audit preserves the delegation chain and precise log link without exposing raw payloads or the extra entry" {
  cat >"$LOGS" <<'EOF'
[
  {"timestamp":"2025-12-31T23:01:02.123456789Z","insertId":"a/b+&\"c","resource":{"labels":{"region":"other"}},
   "protoPayload":{"serviceName":"run.googleapis.com","methodName":"google.cloud.run.v2.Services.UpdateService",
    "resourceName":"projects/sample-project/locations/asia-northeast1/services/api",
    "request":{"value":"sensitive"},"authenticationInfo":{"principalEmail":"deploy@example.com",
     "serviceAccountDelegationInfo":[{"principalSubject":"principal://ci"},{"firstPartyPrincipal":{"principalEmail":"build@example.com"}}],
     "serviceDelegationHistory":{"originalPrincipal":"user:alice@example.com"}}}},
  {"insertId":"extra"}
]
EOF
  run -0 scripts/audit/read.py --until=1767225600 --since=24h --limit=1
  [[ $output != *sensitive* && $output != *extra* ]]
  "$python" - "$output" <<'PY'
import json, sys
from urllib.parse import unquote
report = json.loads(sys.argv[1])
assert report["more"]
entry, = report["entries"]
assert entry["time"] == "2026-01-01 08:01:02"
assert entry["actor"] == "deploy@example.com"
assert entry["delegatedBy"] == ["principal://ci", "build@example.com"]
assert entry["originalPrincipal"] == "user:alice@example.com"
assert entry["location"] == "asia-northeast1"
assert entry["resource"] == "projects/sample-project/locations/asia-northeast1/services/api"
assert entry["url"].startswith("https://console.cloud.google.com/logs/query;query=")
assert entry["url"].endswith("?project=sample-project")
assert "a%2Fb%2B%26%5C%22c" in entry["url"]
query = unquote(entry["url"].split("query=")[1].split("?")[0])
assert 'logName="projects/sample-project/logs/cloudaudit.googleapis.com%2Factivity"' in query
assert 'timestamp="2025-12-31T23:01:02.123456789Z"' in query
PY
}

@test "audit distinguishes an operation start, completion and failure, sanitizes display text and handles missing identities" {
  cat >"$LOGS" <<'EOF'
[
  {"operation":{"last":true},"protoPayload":{"status":{"code":7},"authenticationInfo":{"principalSubject":"principal://ci"}}},
  {"operation":{"first":true,"last":true},"protoPayload":{"authenticationInfo":{"principalEmail":"alice@example.com"}}},
  {"operation":{"first":true},"resource":{"labels":{"location":"us-east1"}},"protoPayload":{"resourceName":"namespaces/p/services/api\n\t\u001b"}}
]
EOF
  run -0 "${reader[@]}" --since=24h
  "$python" - "$output" <<'PY'
import json, sys
entries = json.loads(sys.argv[1])["entries"]
assert [e["result"] for e in entries] == ["ERROR (7)", "OK", "STARTED"]
assert [e["actor"] for e in entries] == ["principal://ci", "alice@example.com", "Unknown"]
assert entries[2]["location"] == "us-east1"
assert entries[2]["resource"] == "namespaces/p/services/api   "
assert entries[2]["url"] == ""
PY
}

@test "audit rejects invalid durations and missing projects before reading logs and preserves gcloud errors" {
  for since in 0h 30 1w 9999999999d; do
    run -2 "${reader[@]}" --since="$since"
  done
  CLOUDSDK_CORE_PROJECT='' run -2 "${reader[@]}" --since=24h
  grep -F 'gcp use' <<<"$output"
  [[ ! -e $CALLS ]]
  FAILURE=PERMISSION_DENIED run -3 --separate-stderr "${reader[@]}" --since=24h
  [[ $stderr == PERMISSION_DENIED && -z $output ]]
}
