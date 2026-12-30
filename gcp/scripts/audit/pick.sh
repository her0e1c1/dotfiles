#!/usr/bin/env bash
set -euo pipefail

since=${usage_since-24h}
if [[ ! $since =~ ^[1-9][0-9]*[mhd]$ ]]; then
  echo "Use --since with a positive duration such as 30m, 24h or 7d." >&2
  exit 2
fi

until_time=$(date +%s)
limit=1000
filters='{}'

load_entries() {
  if [[ -t 2 ]]; then
    printf 'Reading Admin Activity for the last %s (up to %s entries)...\n' "$since" "$limit" >&2
  fi
  report=$(./run.sh scripts/audit/read.py --since="$since" --until="$until_time" --limit="$limit" </dev/null)
  project=$(jq -er '.project' <<<"$report")
  if jq -e '.entries == []' <<<"$report" >/dev/null; then
    echo "No Admin Activity logs found in $project in the last $since. Try a longer --since."
    exit 0
  fi
  header="$project  •  Last $since"
  bindings=()
  if jq -e '.more' <<<"$report" >/dev/null; then
    header+="  •  Latest $limit entries only  •  Ctrl-L: load more"
    bindings=(--bind 'ctrl-l:become(echo more)')
  fi
}

pick() {
  local step=$1 prompt=$2 choices context
  context=$(jq -r '[.service, .location, .resource, .method] | map(select(. != null and . != "")) | join("  /  ")' <<<"$filters")
  while :; do
    choices=$(jq -r --arg step "$step" --argjson filters "$filters" -f scripts/audit/choices.jq <<<"$report")
    choice=$(fzf --no-multi --wrap --delimiter='\t' --with-nth=2.. --accept-nth=1 \
      --prompt "$prompt > " --header "$header${context:+$'\n'$context}" \
      ${bindings[@]+"${bindings[@]}"} "${@:3}" <<<"$choices")
    [[ $choice == more ]] || break
    limit=$((limit * 2))
    load_entries
  done
}

load_entries
pick service Service
filters=$choice
pick resource Resource
filters=$choice
pick method Operation
filters=$choice
pick entry 'Entry (JST)' --no-sort
jq -r --argjson index "$choice" '
  "Project       \(.project)",
  (.entries[$index] |
    "Time          \(.time) JST",
    "Service       \(.service)",
    "Operation     \(.method)",
    "Resource      \(.resource)",
    (if .location != "" then "Location      \(.location)" else empty end),
    "Actor         \(.actor)",
    (.delegatedBy[] | "Delegated by  \(.)"),
    (if .originalPrincipal != "" then "Initiated by  \(.originalPrincipal)" else empty end),
    "Result        \(.result)",
    (if .url != "" then "\nLogs Explorer\n\(.url)" else empty end))
' <<<"$report"
