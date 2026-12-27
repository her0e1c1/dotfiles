#!/usr/bin/env bash
set -euo pipefail

die() {
  echo "$1" >&2
  exit 1
}

name=$1 branch=$2 dry_run=$3
config=$(./config.sh build-presets)
project=$(jq -r '.project // empty' <<<"$config")
location=$(jq -r '.location // empty' <<<"$config")
[[ -n $project && -n $location ]] || die "Set project and location with gcp edit-target."
[[ ${CLOUDSDK_CORE_PROJECT:-$project} == "$project" ]] || die "Unset CLOUDSDK_CORE_PROJECT to run a preset for this target."

if [[ -z $name ]]; then
  names=$(jq -r '.cb // {} | keys[]' <<<"$config")
  [[ -n $names ]] || die "no Cloud Build presets. Add one with gcp edit-target. See gcp cb --help."
  name=$(printf '%s\n' "$names" | fzf --no-multi --prompt "Cloud Build ($project) > ")
fi
preset=$(jq -ce --arg name "$name" '.cb[$name] // error("unknown Cloud Build preset \($name)")' <<<"$config")
trigger=$(jq -r '.trigger // empty' <<<"$preset")
[[ $trigger =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ ]] || die "Set cb.$name.trigger to a trigger ID or name in this project."

set --
for field in branch tag sha; do
  value=$(jq -r --arg field "$field" '.[$field] // empty' <<<"$preset")
  [[ -n $value ]] || continue
  [[ $# == 0 ]] || die "Set only one of branch, tag or sha in cb.$name."
  set -- "--$field=$value"
done
[[ -z $branch ]] || set -- "--branch=$branch"

pairs=$(jq -c '.substitutions // {} | to_entries | sort_by(.key) | map(.key + "=" + .value)' <<<"$preset")
if [[ $pairs != '[]' ]]; then
  delimiter=, prefix=
  if jq -e 'any(.[]; contains(","))' <<<"$pairs" >/dev/null; then
    delimiter='|'
    while [[ $pairs == *"$delimiter"* ]]; do delimiter=":$delimiter"; done
    prefix="^$delimiter^"
  fi
  IFS= read -r -d '' values < <(jq -j --arg sep "$delimiter" 'join($sep), "\u0000"' <<<"$pairs")
  set -- "$@" "--substitutions=$prefix$values"
fi

if [[ $dry_run == true ]]; then
  printf 'gcloud builds triggers run %s ' "$trigger"
  jq -nr --args '$ARGS.positional | @sh' -- "--project=$project" "--region=$location" "$@"
  exit 0
fi
exec ./run.sh bash scripts/cloudbuild/trigger.sh "$trigger" "$project" "$location" "$@"
