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

target_table() {
  awk -F '\t' -v OFS='\t' -v extra="${1:-}" '
    BEGIN {
      selected = ENVIRON["GCP_TARGET"] ""
      print "  NAME", "PROJECT" (extra == "" ? "" : OFS extra)
    }
    {
      marker = $1 == selected && $1 != "-" ? "* " : "  "
      project = $2 == "" ? "-" : $2
      if (extra == "") print marker $1, project
      else if (extra == "CLUSTER") print marker $1, project, ($3 == "" ? "-" : $3)
      else print marker $1, project, $3
    }
  ' | awk -f table.awk
}

pick_target() {
  local rows
  rows=$(target_rows GOOGLE_CLOUD_PROJECT CLUSTER_NAME) || return
  if [[ -z $rows ]]; then
    report_no_targets
    return 1
  fi
  target_table CLUSTER <<<"$rows" |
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

with_project_names() {
  awk -F '\t' -v OFS='\t' '
    !NF { next }
    input == "projects" {
      ids[++count] = $1
      names[$1] = $2
      next
    }
    {
      print $1, $2, ($2 in names ? names[$2] : "-")
      used[$2] = 1
    }
    END {
      for (i = 1; i <= count; i++) {
        id = ids[i]
        if (!(id in used)) print "-", id, names[id]
      }
    }
  ' input=projects <(printf '%s\n' "$1") input=targets -
}

list_targets() {
  local rows projects extra=
  rows=$(target_rows GOOGLE_CLOUD_PROJECT)
  if [[ ${usage_all:-} == true ]]; then
    projects=$(list_projects)
    rows=$(with_project_names "$projects" <<<"$rows")
    extra=PROJECT_NAME
  fi
  if [[ -z $rows ]]; then
    report_no_targets
  else
    target_table "$extra" <<<"$rows"
  fi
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
    input == "targets" {
      targets[$2] = $2 in targets ? targets[$2] ", " $1 : $1
      next
    }
    { print $1, $2, ($1 in targets ? targets[$1] : "-") }
  ' input=targets - input=projects <(printf '%s\n' "$projects") <<<"$rows" | awk -f table.awk |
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
  if [[ -e $file ]]; then
    echo "$file already exists. Edit it with: gcp target edit $1" >&2
    return 1
  fi
  printf '%s\n' "$file"
}

add_target() {
  local name project file
  if [[ -n ${usage_name+set} ]]; then
    name=$usage_name
    file=$(new_target_file "$name")
  fi
  project=${usage_project-$(pick_project)}
  check_project_id "$project"
  if [[ -z ${usage_name+set} ]]; then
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
edit) edit_target ;;
rm) remove_target ;;
*)
  echo 'Usage: targets.sh use|list|add|edit|rm' >&2
  exit 2
  ;;
esac
