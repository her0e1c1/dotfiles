#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../lib/target.sh"

usage() {
  case $action in
  use)
    echo 'Usage: gcp use [name] | gcp use --unset'
    echo 'Select a target for this Bash shell or clear the selection with --unset.'
    echo 'Omit the name to search by name, project, location or cluster with fzf.'
    echo 'Without the shell function, use prints the name. Scripts should set GCP_TARGET.'
    ;;
  list)
    echo 'Usage: gcp target list [--all]'
    echo 'Show projects, locations and clusters. * marks the selected target.'
    echo 'Use --all to include project names and projects with no target.'
    ;;
  add)
    echo 'Usage: gcp target add [name] [--project <id>]'
    echo 'Create ~/.config/gcp/<name>.env from .env.example. Omit --project for fzf.'
    echo 'Omit the name to enter it at a prompt that defaults to the project ID.'
    ;;
  copy)
    echo 'Usage: gcp target copy [source] [name]'
    echo 'Copy a local target including secrets and DELETE_ENABLED. Never overwrite a target.'
    echo 'Omit the source to choose with fzf and the new name to enter it at a prompt.'
    ;;
  edit)
    echo 'Usage: gcp target edit [name]'
    echo 'Open ~/.config/gcp/<name>.env in vi. The name defaults to GCP_TARGET.'
    ;;
  rm)
    echo 'Usage: gcp target rm [name]'
    echo 'Confirm removal of only ~/.config/gcp/<name>.env. Omit the name to choose with fzf.'
    echo 'First stop SQL services with gcp sql down and clear the selection with gcp use --unset.'
    echo 'Cloud resources, sign-in and kubeconfig stay intact.'
    ;;
  *)
    cat <<'EOF'
Usage: gcp target [command]
Use a separate target per region. Set LOCATION to a region or GKE zone.
Cloud SQL, Cloud Build and billing setup use the region. Project-wide commands can omit LOCATION.

Commands:
  list  List targets and mark the selected one (default)
  add   Create a local target
  copy  Copy a target including secrets and DELETE_ENABLED
  edit  Edit a target with vi
  rm    Confirm removal of a local target file
EOF
    ;;
  esac
}

invalid() {
  usage >&2
  exit 2
}

pick_target() {
  local table
  table=$(python3 -B src/gcp_cli/target_table.py list) || return
  [[ -n $table ]] || return 1
  fzf --header-lines=1 --select-1 --no-multi --delimiter=' +' --accept-nth=2 --prompt 'GCP target > ' <<<"$table"
}

existing_target_file() {
  local name=$1 file names
  file=$(target_file "$name") || return
  if [[ ! -f $file ]]; then
    names=$(python3 -B src/gcp_cli/target_table.py names) || return
    echo "No target named '$name'. Targets: ${names//$'\n'/ }" >&2
    return 1
  fi
  printf '%s\n' "$file"
}

use_target() {
  local name file project
  if [[ $clear == true ]]; then
    (($#)) || return 0
    echo "Pass a target name or --unset, not both." >&2
    exit 2
  fi
  name=${1-$(pick_target)}
  file=$(existing_target_file "$name")
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    project=$(python3 src/gcp_cli/target_env.py "$file" GOOGLE_CLOUD_PROJECT)
    if [[ $project != "$CLOUDSDK_CORE_PROJECT" ]]; then
      echo "Target $name has GOOGLE_CLOUD_PROJECT=${project:-<unset>}, but CLOUDSDK_CORE_PROJECT=$CLOUDSDK_CORE_PROJECT." >&2
      echo "Run 'unset CLOUDSDK_CORE_PROJECT' and try again." >&2
      exit 2
    fi
  fi
  printf '%s\n' "$name"
}

pick_project() {
  local rows
  rows=$(python3 -B src/gcp_cli/target_table.py projects) || return
  fzf --header-lines=1 --no-multi --accept-nth=1 --prompt 'GCP project > ' <<<"$rows"
}

check_project_id() {
  local LC_ALL=C
  if [[ ! $1 =~ ^[a-z][a-z0-9-]{4,28}[a-z0-9]$ ]]; then
    echo "A project ID has 6 to 30 lowercase letters, digits and hyphens, starts with a letter and does not end with a hyphen." >&2
    exit 2
  fi
}

new_target_file() {
  local file
  file=$(target_file "$1") || return
  if [[ -e $file || -L $file ]]; then
    echo "$file already exists. Edit it with: gcp target edit $1" >&2
    return 1
  fi
  printf '%s\n' "$file"
}

add_target() {
  local name project file
  if (($#)); then
    name=$1
    file=$(new_target_file "$name")
  fi
  project=${project_id-$(pick_project)}
  check_project_id "$project"
  if (($# == 0)); then
    IFS= read -rp "Target name [$project]: " name
    name=${name:-$project}
    file=$(new_target_file "$name")
  fi

  umask 077
  mkdir -p "$(dirname "$file")"
  set -o noclobber
  sed "s/^# GOOGLE_CLOUD_PROJECT=.*/GOOGLE_CLOUD_PROJECT=$project/" .env.example >"$file"
  echo "Created $file for the project $project."
  echo "To use this target in this shell, run: gcp use $name"
}

copy_target() {
  local source source_file name file
  source=${1-$(pick_target)}
  source_file=$(existing_target_file "$source")
  if (($# == 2)); then
    name=$2
  else
    IFS= read -rp "New target name (copy of $source): " name
  fi
  file=$(new_target_file "$name")
  umask 077
  set -o noclobber
  cat <"$source_file" >"$file"
  echo "Copied $source to $file."
  echo "To use this target in this shell, run: gcp use $name"
}

edit_target() {
  local name=${1-${GCP_TARGET:-}} file
  if [[ -z $name ]]; then
    echo "No target is selected. Name one, as in 'gcp target edit dev', or choose one with gcp use." >&2
    exit 2
  fi
  file=$(target_file "$name")
  if [[ ! -f $file ]]; then
    echo "Missing $file. Create it with: gcp target add $name" >&2
    exit 1
  fi
  exec vi "$file"
}

remove_target() {
  local name file project answer
  name=${1-$(pick_target)}
  file=$(existing_target_file "$name")
  if [[ $name == "${GCP_TARGET:-}" ]]; then
    echo "Target $name is selected. Run 'gcp use --unset' before removing it." >&2
    exit 2
  fi
  project=$(python3 src/gcp_cli/target_env.py "$file" GOOGLE_CLOUD_PROJECT)
  {
    printf 'Target   %s\nProject  %s\nFile     ~%s\n\n' "$name" "${project:--}" "${file#"$HOME"}"
    echo "If SQL services are running, stop them first with 'GCP_TARGET=$name gcp sql down'."
    echo "The kubeconfig is kept. Check the context if you reuse this name."
    printf 'Remove this local target? [y/N] '
  } >&2
  if ! IFS= read -r answer || [[ $answer != [yY] ]]; then
    echo "Cancelled. Nothing removed." >&2
    exit 1
  fi
  unlink "$file"
  echo "Removed local target $name."
}

action=$1
shift
if [[ $action == target ]]; then
  case ${1-list} in
  -h | --help)
    usage
    exit 0
    ;;
  list | add | copy | edit | rm) action=${1-list} ;;
  *) invalid ;;
  esac
  if (($#)); then shift; fi
fi

clear=false
mode=list
unset project_id
args=()
while (($#)); do
  case $1 in
  -h | --help)
    usage
    exit 0
    ;;
  --unset)
    [[ $action == use ]] || invalid
    clear=true
    ;;
  --all)
    [[ $action == list ]] || invalid
    mode=all
    ;;
  --project)
    [[ $action == add && $# -ge 2 && $2 != -* ]] || invalid
    shift
    project_id=$1
    ;;
  --project=*)
    [[ $action == add ]] || invalid
    project_id=${1#*=}
    ;;
  --)
    shift
    args+=("$@")
    break
    ;;
  -?*) invalid ;;
  *) args+=("$1") ;;
  esac
  shift
done
set -- ${args[@]+"${args[@]}"}
case $action:$# in
use:0 | use:1) use_target "$@" ;;
list:0) exec python3 -B src/gcp_cli/target_table.py "$mode" ;;
add:0 | add:1) add_target "$@" ;;
copy:0 | copy:1 | copy:2) copy_target "$@" ;;
edit:0 | edit:1) edit_target "$@" ;;
rm:0 | rm:1) remove_target "$@" ;;
*) invalid ;;
esac
