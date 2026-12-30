#!/usr/bin/env bash
set -euo pipefail
source ./target-value.sh

target_rows() {
  local file name key value
  for file in "$HOME"/.config/gcp/*.env; do
    [[ -f $file ]] || continue
    name=${file##*/}
    [[ $name != *[[:space:]]* ]] || continue
    printf '%s' "${name%.env}"
    for key; do
      value=$(target_value "$file" "$key")
      printf '\t%s' "$value"
    done
    printf '\n'
  done | LC_ALL=C sort
}

report_no_targets() {
  echo "No targets in ~/.config/gcp. Add one with 'gcp target add'." >&2
}

pick_target() {
  local rows
  rows=$(target_rows GOOGLE_CLOUD_PROJECT CLUSTER_NAME) || return
  if [[ -z $rows ]]; then
    report_no_targets
    return 1
  fi
  awk -F '\t' -v OFS='\t' '
    BEGIN { print "  NAME", "PROJECT", "CLUSTER" }
    {
      marker = $1 == (ENVIRON["GCP_TARGET"] "") ? "* " : "  "
      print marker $1, ($2 == "" ? "-" : $2), ($3 == "" ? "-" : $3)
    }
  ' <<<"$rows" | awk -f table.awk |
    fzf --header-lines=1 --select-1 --no-multi --delimiter=' +' --accept-nth=2 --prompt 'GCP target > '
}

existing_target_file() {
  local name=$1 file names
  file=$(./target.sh "$name") || return
  if [[ ! -f $file ]]; then
    names=$(target_rows)
    if [[ -z $names ]]; then
      report_no_targets
      return 1
    fi
    echo "No target named '$name'. Targets: ${names//$'\n'/ }" >&2
    return 1
  fi
  printf '%s\n' "$file"
}

use_target() {
  local name file project
  if [[ ${usage_unset:-} == true ]]; then
    [[ -n ${usage_name+set} ]] || return 0
    echo "Pass a target name or --unset, not both." >&2
    exit 2
  fi
  name=${usage_name-$(pick_target)}
  file=$(existing_target_file "$name")
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    project=$(target_value "$file" GOOGLE_CLOUD_PROJECT)
    if [[ $project != "$CLOUDSDK_CORE_PROJECT" ]]; then
      echo "Target $name has GOOGLE_CLOUD_PROJECT=${project:-<unset>}, but CLOUDSDK_CORE_PROJECT=$CLOUDSDK_CORE_PROJECT." >&2
      echo "Run 'unset CLOUDSDK_CORE_PROJECT' and try again." >&2
      exit 2
    fi
  fi
  printf '%s\n' "$name"
}

list_projects() {
  ./run.sh gcloud projects list --sort-by=projectId '--format=value(projectId,name)' </dev/null
}

list_targets() {
  local rows projects=
  rows=$(target_rows GOOGLE_CLOUD_PROJECT)
  [[ ${usage_all:-} != true ]] || projects=$(list_projects)
  if [[ -z $rows$projects ]]; then
    report_no_targets
    return
  fi
  awk -F '\t' -v OFS='\t' '
    function row(name, project) {
      print name, (project == "" ? "-" : project) (all ? OFS (project in names ? names[project] : "-") : "")
    }
    BEGIN {
      all = ENVIRON["usage_all"] == "true"
      print "  NAME", "PROJECT" (all ? OFS "PROJECT_NAME" : "")
    }
    !NF { next }
    FILENAME != "-" {
      ids[++count] = $1
      names[$1] = $2
      next
    }
    {
      row(($1 == ENVIRON["GCP_TARGET"] ? "* " : "  ") $1, $2)
      used[$2]
    }
    END { for (i = 1; i <= count; i++) if (!(ids[i] in used)) row("  -", ids[i]) }
  ' <(printf '%s\n' "$projects") - <<<"$rows" | awk -f table.awk
}

pick_project() {
  local projects rows
  projects=$(list_projects) || return
  if [[ -z $projects ]]; then
    echo "No projects found. Name one with --project." >&2
    return 1
  fi
  rows=$(target_rows GOOGLE_CLOUD_PROJECT) || return
  awk -F '\t' -v OFS='\t' '
    BEGIN { print "PROJECT_ID", "NAME", "TARGETS" }
    FILENAME == "-" {
      targets[$2] = $2 in targets ? targets[$2] ", " $1 : $1
      next
    }
    { print $1, $2, ($1 in targets ? targets[$1] : "-") }
  ' - <(printf '%s\n' "$projects") <<<"$rows" | awk -f table.awk |
    fzf --header-lines=1 --no-multi --accept-nth=1 --prompt 'GCP project > '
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
  file=$(./target.sh "$1") || return
  if [[ -e $file || -L $file ]]; then
    echo "$file already exists. Edit it with: gcp target edit $1" >&2
    return 1
  fi
  printf '%s\n' "$file"
}

add_target() {
  local name project file
  [[ -z ${usage_name+set} ]] || file=$(new_target_file "$usage_name")
  if [[ -n ${usage_project+set} ]]; then
    project=$usage_project
  else
    project=$(pick_project)
  fi
  check_project_id "$project"
  if [[ -n ${usage_name+set} ]]; then
    name=$usage_name
  else
    IFS= read -rp "Target name [$project]: " name
    name=${name:-$project}
    file=$(new_target_file "$name")
  fi
  umask 077
  mkdir -p "$(dirname "$file")"
  sed "s/^# GOOGLE_CLOUD_PROJECT=.*/GOOGLE_CLOUD_PROJECT=$project/" .env.example >"$file"
  echo "Created $file for the project $project."
  echo "To use this target in this shell, run: gcp use $name"
}

copy_target() {
  local source source_file name file
  source=${usage_source-$(pick_target)}
  source_file=$(existing_target_file "$source")
  if [[ -n ${usage_name+set} ]]; then
    name=$usage_name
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
  local name=${usage_name:-${GCP_TARGET:-}} file
  if [[ -z $name ]]; then
    echo "No target is selected. Name one, as in 'gcp target edit dev', or choose one with gcp use." >&2
    exit 2
  fi
  file=$(./target.sh "$name")
  if [[ ! -f $file ]]; then
    echo "Missing $file. Create it with: gcp target add $name" >&2
    exit 1
  fi
  exec vi "$file"
}

remove_target() {
  local name file project answer
  name=${usage_name-$(pick_target)}
  file=$(existing_target_file "$name")
  if [[ $name == "${GCP_TARGET:-}" ]]; then
    echo "Target $name is selected. Run 'gcp use --unset' before removing it." >&2
    exit 2
  fi
  project=$(target_value "$file" GOOGLE_CLOUD_PROJECT)
  {
    printf 'Target   %s\nProject  %s\nFile     ~%s\n\n' "$name" "${project:--}" "${file#"$HOME"}"
    echo "If SQL services are running, stop them first with 'GCP_TARGET=$name gcp sql-down'."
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

case ${1:-} in
use) use_target ;;
list) list_targets ;;
add) add_target ;;
copy) copy_target ;;
edit) edit_target ;;
rm) remove_target ;;
*)
  echo 'Usage: targets.sh use|list|add|copy|edit|rm' >&2
  exit 2
  ;;
esac
