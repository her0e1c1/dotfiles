#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../../target-value.sh"

fail() {
  echo "$1" >&2
  exit 2
}

file=$(./target.sh "${GCP_TARGET:-}")
[[ -f $file ]] || fail "Missing $file. Create it with gcp target add $GCP_TARGET."
project=$(target_value "$file" GOOGLE_CLOUD_PROJECT)
location=$(target_value "$file" LOCATION)
region=$(region_for_location "$location")
[[ -n $project && -n $region ]] || fail "Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit $GCP_TARGET."
[[ ${CLOUDSDK_CORE_PROJECT:-$project} == "$project" ]] ||
  fail "CLOUDSDK_CORE_PROJECT differs from $project. Unset it or choose another target."
unset CLOUDSDK_CORE_PROJECT
scope=("--project=$project" "--region=$region")

trigger_rows() {
  ./run.sh gcloud builds triggers list "${scope[@]}" --quiet --sort-by=name --format=json </dev/null |
    jq -r --arg mode "$1" '
      .[] | select($mode != "run" or .disabled != true) |
      (.repositoryEventConfig // .github // .developerConnectEventConfig // .bitbucketServerTriggerConfig // {}) as $event |
      ($event.repository // $event.gitRepositoryLink // $event.name // $event.repoSlug //
       .triggerTemplate.repoName // .sourceToBuild.repository // .sourceToBuild.uri // "-") as $repo |
      ($event.push // $event.pullRequest // .triggerTemplate // {}) as $filter |
      ($filter.branch // $filter.tag // $filter.branchName // $filter.tagName // .sourceToBuild.ref // "-") as $ref |
      [.name // .id, ($repo | split("/") | last),
       (if $filter.invertRegex then "except " + $ref else $ref end),
       (if .disabled then "DISABLED" else "ENABLED" end)]
      | map(gsub("[[:cntrl:]]"; " ")) | join("\t")'
}

trigger_table() {
  {
    printf 'NAME\tREPOSITORY\tREF\tSTATUS\n'
    trigger_rows "$1"
  } | awk -f table.awk
}

pick_trigger() {
  local rows
  rows=$(trigger_table run) || return
  [[ $rows == *$'\n'* ]] || fail "No enabled triggers in $project ($region)."
  unset FZF_DEFAULT_OPTS FZF_DEFAULT_OPTS_FILE
  fzf --header="$project / $region" --header-lines=1 --no-multi --no-select-1 \
    --accept-nth=1 --prompt 'Trigger > ' <<<"$rows"
}

case "$1" in
list)
  printf 'Project  %s\nRegion   %s\n\n' "$project" "$region"
  trigger_table list
  exit
  ;;
names)
  trigger_rows "$2" | cut -f1
  exit
  ;;
show) name=${usage_name:?} ;;
run)
  flags=(${usage_branch+"--branch=$usage_branch"} ${usage_tag+"--tag=$usage_tag"} ${usage_sha+"--sha=$usage_sha"})
  ((${#flags[@]} <= 1)) || fail "Specify at most one of --branch, --tag and --sha."
  case ${flags[0]-} in
  --branch= | --tag= | --sha=) fail "Specify a non-empty branch, tag or commit." ;;
  *) ;;
  esac
  [[ -z ${usage_substitutions+x} ]] || flags+=("--substitutions=$usage_substitutions")
  name=${usage_name-$(pick_trigger)}
  ;;
*) fail "Expected list, show or run." ;;
esac

[[ $name =~ ^[a-zA-Z0-9][a-zA-Z0-9-]*$ ]] || fail "Pass a trigger name or ID in the selected target."
args=("$name" "${scope[@]}" --quiet)
if [[ $1 == show ]]; then
  exec ./run.sh gcloud builds triggers describe "${args[@]}"
fi
args+=("${flags[@]}")
if [[ ${usage_dry_run:-} == true ]]; then
  printf 'gcloud builds triggers run'
  printf ' %q' "${args[@]}"
  printf '\n'
  exit
fi
exec ./run.sh bash scripts/cloudbuild/run.sh "${args[@]}"
