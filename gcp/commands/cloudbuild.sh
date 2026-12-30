#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../lib/region.sh"
source "$(dirname "$0")/../lib/target.sh"

fail() {
  echo "$1" >&2
  exit 2
}

usage() {
  case ${1-} in
  list)
    echo 'Usage: gcp trigger list'
    echo 'List all triggers, including disabled ones, with repositories and ref patterns.'
    ;;
  show)
    echo 'Usage: gcp trigger show <name>'
    echo 'Show the Cloud Build configuration of a trigger by name or ID.'
    ;;
  run)
    cat <<'EOF'
Usage: gcp trigger run [name] [--branch <branch> | --tag <tag> | --sha <commit>]
                       [--substitutions <values>] [--dry-run]
Start a build, stream the logs and wait up to 60 minutes for the result.
Omit the trigger name or ID to choose an enabled trigger with fzf.
Use --substitutions to override values, for example _ENV=dev,_TAG=v1.
Use --dry-run to print the command including substitution values without starting a build.
EOF
    ;;
  *)
    cat <<'EOF'
Usage: gcp trigger [command]
Use the project and region of the selected target.

Commands:
  list  List Cloud Build triggers (default)
  show  Show the configuration of one trigger
  run   Start a build and stream its logs
EOF
    ;;
  esac
}

load_scope() {
  local file location
  file=$(target_file "${GCP_TARGET:-}")
  [[ -f $file ]] || fail "Missing $file. Create it with gcp target add $GCP_TARGET."
  {
    IFS= read -r project
    IFS= read -r location
  } < <(python3 lib/target_env.py "$file" GOOGLE_CLOUD_PROJECT LOCATION)
  region=$(region_for_location "$location")
  [[ -n $project && -n $region ]] || fail "Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit $GCP_TARGET."
  [[ ${CLOUDSDK_CORE_PROJECT:-$project} == "$project" ]] ||
    fail "CLOUDSDK_CORE_PROJECT differs from $project. Unset it or choose another target."
  unset CLOUDSDK_CORE_PROJECT
  scope=("--project=$project" "--region=$region")
}

trigger_rows() {
  ./run.sh gcloud builds triggers list "${scope[@]}" --quiet --sort-by=name --format=json </dev/null |
    python3 commands/cloudbuild.py "$1"
}

trigger_table() {
  {
    printf 'NAME\tREPOSITORY\tREF\tSTATUS\n'
    trigger_rows "$1"
  } | python3 lib/table.py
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

run_trigger() {
  local name='' option value revision='' substitutions='' dry_run=false
  while (($#)); do
    case $1 in
    --dry-run) dry_run=true ;;
    --branch | --tag | --sha | --substitutions | --branch=* | --tag=* | --sha=* | --substitutions=*)
      option=${1%%=*}
      if [[ $1 == *=* ]]; then
        value=${1#*=}
      else
        (($# >= 2)) && [[ $2 != -* ]] || fail "$option requires a value."
        shift
        value=$1
      fi
      if [[ $option == --substitutions ]]; then
        substitutions="--substitutions=$value"
      else
        [[ -z $revision ]] || fail "Specify at most one of --branch, --tag and --sha."
        [[ -n $value ]] || fail "Specify a non-empty branch, tag or commit."
        revision="$option=$value"
      fi
      ;;
    -*) fail "Unknown option: $1" ;;
    *)
      [[ -z $name ]] || fail "Specify only one trigger name or ID."
      validate_name "$1"
      name=$1
      ;;
    esac
    shift
  done
  load_scope
  if [[ -z $name ]]; then
    name=$(pick_trigger)
    validate_name "$name"
  fi
  local args=("$name" "${scope[@]}" --quiet)
  [[ -z $revision ]] || args+=("$revision")
  [[ -z $substitutions ]] || args+=("$substitutions")

  if [[ $dry_run == true ]]; then
    printf 'gcloud builds triggers run'
    printf ' %q' "${args[@]}"
    printf '\n'
    return
  fi
  exec ./run.sh bash container/cloudbuild.sh "${args[@]}"
}

action=${1-list}
for arg; do
  if [[ $arg == --help || $arg == -h ]]; then
    usage "$action"
    exit 0
  fi
done
if (($#)); then shift; fi
case $action in
list)
  (($# == 0)) || fail "Usage: gcp trigger list"
  load_scope
  printf 'Project  %s\nRegion   %s\n\n' "$project" "$region"
  trigger_table list
  ;;
names)
  [[ $# == 1 && ($1 == run || $1 == show) ]] || fail "Expected run or show."
  load_scope
  trigger_rows "$1" | cut -f1
  ;;
show)
  (($# == 1)) || fail "Usage: gcp trigger show <name>"
  validate_name "$1"
  load_scope
  exec ./run.sh gcloud builds triggers describe "$1" "${scope[@]}" --quiet
  ;;
run) run_trigger "$@" ;;
*) fail "Expected list, show or run." ;;
esac
