#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../../region.sh"

fail() {
  echo "$1" >&2
  exit 2
}

file=$(./target.sh "${GCP_TARGET:-}")
[[ -f $file ]] || fail "Missing $file. Create it with gcp target add $GCP_TARGET."
{
  IFS= read -r project
  IFS= read -r location
} < <(python3 target_env.py "$file" GOOGLE_CLOUD_PROJECT LOCATION)
region=$(region_for_location "$location")
[[ -n $project && -n $region ]] || fail "Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit $GCP_TARGET."
[[ ${CLOUDSDK_CORE_PROJECT:-$project} == "$project" ]] ||
  fail "CLOUDSDK_CORE_PROJECT differs from $project. Unset it or choose another target."
unset CLOUDSDK_CORE_PROJECT
scope=("--project=$project" "--region=$region")

trigger_rows() {
  ./run.sh gcloud builds triggers list "${scope[@]}" --quiet --sort-by=name --format=json </dev/null |
    python3 scripts/cloudbuild/triggers.py "$1"
}

trigger_table() {
  {
    printf 'NAME\tREPOSITORY\tREF\tSTATUS\n'
    trigger_rows "$1"
  } | python3 table.py
}

pick_trigger() {
  local rows
  rows=$(trigger_table run) || return
  [[ $rows == *$'\n'* ]] || fail "No enabled triggers in $project ($region)."
  unset FZF_DEFAULT_OPTS FZF_DEFAULT_OPTS_FILE
  fzf --header="$project / $region" --header-lines=1 --no-multi --no-select-1 \
    --accept-nth=1 --prompt 'Trigger > ' <<<"$rows"
}

validate_name() {
  [[ $1 =~ ^[a-zA-Z0-9][a-zA-Z0-9-]*$ ]] || fail "Pass a trigger name or ID in the selected target."
}

show_trigger() {
  local name=${usage_name:?}
  validate_name "$name"
  exec ./run.sh gcloud builds triggers describe "$name" "${scope[@]}" --quiet
}

run_trigger() {
  local name
  local revisions=(
    ${usage_branch+"--branch=$usage_branch"}
    ${usage_tag+"--tag=$usage_tag"}
    ${usage_sha+"--sha=$usage_sha"}
  )
  ((${#revisions[@]} <= 1)) || fail "Specify at most one of --branch, --tag and --sha."
  case ${revisions[0]-} in
  --branch= | --tag= | --sha=) fail "Specify a non-empty branch, tag or commit." ;;
  *) ;;
  esac

  name=${usage_name-$(pick_trigger)}
  validate_name "$name"
  local args=("$name" "${scope[@]}" --quiet)
  if ((${#revisions[@]})); then
    args+=("${revisions[0]}")
  fi
  if [[ -n ${usage_substitutions+x} ]]; then
    args+=("--substitutions=$usage_substitutions")
  fi

  if [[ ${usage_dry_run:-} == true ]]; then
    printf 'gcloud builds triggers run'
    printf ' %q' "${args[@]}"
    printf '\n'
    return
  fi
  exec ./run.sh bash scripts/cloudbuild/run.sh "${args[@]}"
}

case "$1" in
list)
  printf 'Project  %s\nRegion   %s\n\n' "$project" "$region"
  trigger_table list
  ;;
names) trigger_rows "$2" | cut -f1 ;;
show) show_trigger ;;
run) run_trigger ;;
*) fail "Expected list, show or run." ;;
esac
