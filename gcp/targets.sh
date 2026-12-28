#!/usr/bin/env bash
set -euo pipefail
source ./target-value.sh

target_rows() {
  local file name project
  for file in "$HOME"/.config/gcp/*.env; do
    [[ -f $file ]] || continue
    name=${file##*/}
    project=$(target_value "$file" GOOGLE_CLOUD_PROJECT)
    printf '%s\t%s\n' "${name%.env}" "$project"
  done | LC_ALL=C sort
}

table() {
  awk -F '\t' '
    {
      rows[NR] = $0
      for (i = 1; i < NF; i++) if (length($i) > width[i]) width[i] = length($i)
    }
    END {
      for (r = 1; r <= NR; r++) {
        n = split(rows[r], cells, FS)
        for (i = 1; i < n; i++) printf "%-*s  ", width[i], cells[i]
        print cells[n]
      }
    }
  '
}

report_no_targets() {
  echo "No targets in ~/.config/gcp. Add one with 'gcp target add'." >&2
}

use_target() {
  local rows names name file
  if [[ ${usage_unset:-} == true ]]; then
    [[ -n ${usage_name+set} ]] || return 0
    echo "Pass a target name or --unset, not both." >&2
    exit 2
  fi
  rows=$(target_rows)
  if [[ -z $rows ]]; then
    report_no_targets
    exit 1
  fi
  names=$(cut -f 1 <<<"$rows")
  if [[ -n ${usage_name+set} ]]; then
    name=$usage_name
  else
    name=$(fzf --select-1 --prompt 'GCP target > ' <<<"$names")
  fi
  file=$(./target.sh "$name")
  if [[ ! -f $file ]]; then
    echo "No target named '$name'. Targets: ${names//$'\n'/ }" >&2
    exit 1
  fi
  printf '%s\n' "$name"
}

list_projects() {
  ./run.sh gcloud projects list --sort-by=projectId '--format=value(projectId,name)' </dev/null
}

list_targets() {
  local rows projects=
  rows=$(target_rows)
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
  ' <(printf '%s\n' "$projects") - <<<"$rows" | table
}

pick_project() {
  local projects rows
  projects=$(list_projects) || return
  if [[ -z $projects ]]; then
    echo "No projects found. Name one with --project." >&2
    return 1
  fi
  rows=$(target_rows) || return
  awk -F '\t' -v OFS='\t' '
    BEGIN { print "PROJECT_ID", "NAME", "TARGETS" }
    FILENAME == "-" {
      targets[$2] = $2 in targets ? targets[$2] ", " $1 : $1
      next
    }
    { print $1, $2, ($1 in targets ? targets[$1] : "-") }
  ' - <(printf '%s\n' "$projects") <<<"$rows" | table |
    fzf --header-lines=1 --no-multi --accept-nth=1 --prompt 'GCP project > '
}

check_project_id() {
  local LC_ALL=C
  if [[ ! $1 =~ ^[a-z][a-z0-9-]{4,28}[a-z0-9]$ ]]; then
    echo "A project ID has 6 to 30 lowercase letters, digits and hyphens, starts with a letter and does not end with a hyphen." >&2
    exit 2
  fi
}

check_new_target() {
  local file
  file=$(./target.sh "$1")
  if [[ -e $file ]]; then
    echo "$file already exists. Edit it with: gcp target edit $1" >&2
    exit 1
  fi
}

add_target() {
  local name project file
  [[ -z ${usage_name+set} ]] || check_new_target "$usage_name"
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
    check_new_target "$name"
  fi
  file=$(./target.sh "$name")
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

case ${1:-} in
use) use_target ;;
list) list_targets ;;
add) add_target ;;
edit) edit_target ;;
*)
  echo 'Usage: targets.sh use|list|add|edit' >&2
  exit 2
  ;;
esac
