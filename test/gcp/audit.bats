#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  mkdir -p scripts/audit bin
  cp "$BATS_TEST_DIRNAME"/../../gcp/scripts/audit/{pick.sh,choices.jq} scripts/audit/
  export PATH="$PWD/bin:$PATH"
  unset usage_since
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
  cat >bin/fzf <<'SH'
#!/usr/bin/env bash
[[ " $* " == *' --with-nth=2.. --accept-nth=1 '* ]] || exit 2
step=$(wc -l <steps | tr -d ' ')
echo "$*" >>headers
cat >"rows-$step"
echo picked >>steps
match=$(sed -n "$((step + 1))p" answers)
case "$match" in
  cancel) exit 130 ;;
  more) [[ $* == *ctrl-l:become* ]] || exit 1; echo more ;;
  *) awk -F '\t' -v query="$match" 'index($2, query) {print $1; exit}' "rows-$step" ;;
esac
SH
  chmod +x run.sh bin/fzf
  touch steps
  jq -n '
    {time:"2026-12-30 12:30:00", service:"run.googleapis.com", resource:"namespaces/p/services/api",
     location:"asia-northeast1", actor:"deploy@example.com", delegatedBy:["alice@example.com"],
     originalPrincipal:"user:bob@example.com", method:"google.cloud.run.v1.Services.DeleteService",
     result:"OK", url:"https://console.cloud.google.com/logs/query;query=selected?project=sample-project"} as $entry
    | {project:"sample-project", more:false, entries:[
        ($entry + {service:"other.example.com", actor:"other@example.com"}),
        ($entry + {location:"us-west1", actor:"west@example.com"}),
        $entry,
        ($entry + {method:"ReplaceService", actor:"older@example.com", result:"ERROR (7)"})
    ]}' >report
}

@test "audit chooses an exact resource and location from logged changes and keeps the selected actor and link" {
  printf '%s\n' 'Cloud Run' 'api  asia-northeast1' DeleteService deploy >answers
  run -0 --separate-stderr bash scripts/audit/pick.sh
  grep -Ex 'scripts/audit/read.py --since=24h --until=[0-9]+ --limit=1000' calls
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
  jq '.more = true | .entries = .entries[:2]' report >first
  printf '%s\n' 'Cloud Run' 'All resources' 'All operations' more older >answers
  usage_since=7d run -0 --separate-stderr bash scripts/audit/pick.sh
  [[ $(wc -l <calls) -eq 2 ]]
  [[ $(sed -E 's/ --limit=.*//' calls | sort -u | wc -l) -eq 1 ]]
  grep -E -- '--since=7d .*--limit=2000' calls
  grep -F 'Ctrl-L' headers
  [[ $(wc -l <rows-3) -eq 1 && $(wc -l <rows-4) -eq 3 ]]
  head -1 rows-4 | grep -F 'west@example.com'
  grep -F 'older@example.com' <<<"$output"
  grep -F 'ERROR (7)' <<<"$output"
}

@test "audit cancels at the history picker without printing an entry" {
  printf '%s\n' 'All services' 'All resources' 'All operations' cancel >answers
  run -130 bash scripts/audit/pick.sh
  [[ -z $output && $(wc -l <rows-3) -eq 4 ]]
}

@test "audit distinguishes invalid input, no logs and failed searches without opening fzf" {
  for since in '' 0m 1w -1h 1.5d; do
    usage_since="$since" run -2 bash scripts/audit/pick.sh
  done
  [[ ! -e calls ]]
  echo '{"project":"sample-project","more":false,"entries":[]}' >report
  run -0 bash scripts/audit/pick.sh
  [[ $output == *'No Admin Activity logs'*sample-project*24h* ]]
  FAILURE=PERMISSION_DENIED run -3 --separate-stderr bash scripts/audit/pick.sh
  [[ -z $output && $stderr == PERMISSION_DENIED && ! -s steps ]]
}
