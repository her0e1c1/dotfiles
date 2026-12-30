#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  mkdir bin
  export PATH="$PWD/bin:$PATH"
  cat >run.sh <<'SH'
#!/usr/bin/env bash
echo "$*" >>calls
if [[ -n $FAILURE ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
if [[ $4 == --limit=1000 && -f first ]]; then
  cat first
else
  cat report
fi
SH
  cat >bin/fzf <<'PYTHON'
#!/usr/bin/env python3
import sys
from pathlib import Path

args = sys.argv[1:]
assert args[:5] == ["--no-multi", "--wrap", r"--delimiter=\t", "--with-nth=2..", "--accept-nth=1"]
step = len(Path("steps").read_text().splitlines())
with open("headers", "a") as headers:
    print(" ".join(args), file=headers)
rows = sys.stdin.read()
Path(f"rows-{step}").write_text(rows)
with open("steps", "a") as steps:
    print("picked", file=steps)
match = Path("answers").read_text().splitlines()[step]
if match == "cancel":
    sys.exit(130)
if match == "more":
    assert "ctrl-l:become(echo more)" in args
    print("more")
    sys.exit(0)
for row in rows.splitlines():
    index, label = row.split("\t")
    if match in label:
        print(index)
        sys.exit(0)
sys.exit(1)
PYTHON
  chmod +x run.sh bin/fzf
  touch steps
  python3 - <<'PYTHON'
import json
from pathlib import Path

entry = {
    "time": "2026-12-30 12:30:00",
    "service": "run.googleapis.com",
    "resource": "namespaces/p/services/api",
    "location": "asia-northeast1",
    "actor": "deploy@example.com",
    "delegatedBy": ["alice@example.com"],
    "originalPrincipal": "user:bob@example.com",
    "method": "google.cloud.run.v1.Services.DeleteService",
    "result": "OK",
    "url": "https://console.cloud.google.com/logs/query;query=selected?project=sample-project",
}
entries = [
    dict(entry, service="other.example.com", actor="other@example.com"),
    dict(entry, location="us-west1", actor="west@example.com"),
    entry,
    dict(entry, method="ReplaceService", actor="older@example.com", result="ERROR (7)"),
]
report = dict(project="sample-project", more=False, entries=entries)
Path("report").write_text(json.dumps(report))
Path("initial").write_text(json.dumps(dict(report, more=True, entries=entries[:2])))
PYTHON
}

@test "audit chooses an exact resource and location from logged changes and keeps the selected actor and link" {
  printf '%s\n' 'Cloud Run' 'api  asia-northeast1' DeleteService deploy >answers
  run -0 --separate-stderr ./cli.sh audit
  grep -Ex 'container/audit.py --since=24h --until=[0-9]+ --limit=1000' calls
  [[ $(wc -l <calls) -eq 1 ]]
  grep -F 'sample-project' headers
  [[ $(grep -c 'asia-northeast1' headers) -eq 2 ]]
  grep -F 'Cloud Run  run.googleapis.com (3)' rows-0
  grep -F 'other.example.com (1)' rows-0
  grep -F 'api  us-west1' rows-1
  grep -F 'api  asia-northeast1  namespaces/p/services/api (2)' rows-1
  grep -F 'ReplaceService (1)' rows-2
  [[ $(wc -l <rows-3) -eq 1 ]]
  grep -F 'deploy@example.com' rows-3
  diff -u - <(echo "$output") <<'EOF'
Project       sample-project
Time          2026-12-30 12:30:00 JST
Service       run.googleapis.com
Operation     google.cloud.run.v1.Services.DeleteService
Resource      namespaces/p/services/api
Location      asia-northeast1
Actor         deploy@example.com
Delegated by  alice@example.com
Initiated by  user:bob@example.com
Result        OK

Logs Explorer
https://console.cloud.google.com/logs/query;query=selected?project=sample-project
EOF
}

@test "audit shows all matching changes in server order and loads more in the same time window" {
  mv initial first
  printf '%s\n' 'Cloud Run' 'All resources' 'All operations' more older >answers
  run -0 --separate-stderr ./cli.sh audit --since=7d
  [[ $(wc -l <calls) -eq 2 ]]
  [[ $(cut -d' ' -f1-3 calls | sort -u | wc -l) -eq 1 ]]
  grep -E -- '--since=7d .*--limit=2000' calls
  grep -F 'Ctrl-L' headers
  [[ $(wc -l <rows-3) -eq 1 && $(wc -l <rows-4) -eq 3 ]]
  head -1 rows-4 | grep -F 'west@example.com'
  grep -F 'older@example.com' <<<"$output"
  grep -F 'ERROR (7)' <<<"$output"
}

@test "audit cancels at the history picker without printing an entry" {
  printf '%s\n' 'All services' 'All resources' 'All operations' cancel >answers
  run -130 ./cli.sh audit
  [[ -z $output && $(wc -l <rows-3) -eq 4 ]]
}

@test "audit distinguishes invalid input, no logs and failed searches without opening fzf" {
  for since in '' 0m 1w -1h 1.5d; do
    run -2 ./cli.sh audit --since "$since"
  done
  [[ ! -e calls ]]
  echo '{"project":"sample-project","more":false,"entries":[]}' >report
  run -0 ./cli.sh audit
  [[ $output == *'No Admin Activity logs'*sample-project*24h* ]]
  FAILURE=PERMISSION_DENIED run -3 --separate-stderr ./cli.sh audit
  [[ -z $output && $stderr == PERMISSION_DENIED && ! -s steps ]]
}

@test "audit preserves first-seen order and shows full history for all filters" {
  printf '%s\n' 'All services' 'All resources' 'All operations' deploy >answers
  run -0 --separate-stderr ./cli.sh audit
  diff -u - <(cut -f2 rows-0) <<'EOF'
All services (4)
other.example.com (1)
Cloud Run  run.googleapis.com (3)
EOF
  grep -F '2026-12-30 12:30:00  deploy@example.com  DeleteService  OK  run.googleapis.com  namespaces/p/services/api  asia-northeast1  via alice@example.com  initiated by user:bob@example.com' rows-3
  grep -F 'Entry (JST) > ' headers | grep -F -- '--no-sort'
  [[ $(grep -c -- '--no-sort' headers) -eq 1 ]]
  run ! grep -F 'ctrl-l:become' headers
}

@test "audit exits when fzf fails without loading another page or printing a detail" {
  printf '%s\n' missing >answers
  run -1 --separate-stderr ./cli.sh audit
  [[ -z $output && $(wc -l <calls) -eq 1 && $(wc -l <steps) -eq 1 ]]
}

@test "loading more at the operation step keeps the chosen service and region" {
  mv initial first
  printf '%s\n' 'Cloud Run' 'api  us-west1' more DeleteService west >answers
  run -0 ./cli.sh audit
  grep -F 'west@example.com' <<<"$output"
  grep -F 'DeleteService (1)' rows-3
  [[ $(wc -l <rows-4) -eq 1 && $(wc -l <calls) -eq 2 ]]
}
