#!/usr/bin/env bash
set -euo pipefail

projects=$(./run.sh gcloud projects list --sort-by=projectId '--format=value(projectId,name)' </dev/null)
if [[ -z $projects ]]; then
  echo "No projects found."
  exit 0
fi

target_rows() {
  local file project name
  for file in "$HOME"/.config/gcp/*.toml; do
    [[ -f $file ]] || continue
    name=${file##*/}
    name=${name%.toml}
    project=$(./target-env.sh "$name" printenv GOOGLE_CLOUD_PROJECT) || continue
    printf '%s\t%s\n' "$project" "$name"
  done
}

table=$(
  target_rows | LC_ALL=C sort | awk -F '\t' '
    function row(id, name, labels) {
      ids[++count] = id
      names[count] = name
      matches[count] = labels
      if (length(id) > id_width) id_width = length(id)
      if (length(name) > name_width) name_width = length(name)
    }
    BEGIN { row("PROJECT_ID", "NAME", "TARGETS") }
    FILENAME == "-" {
      if ($1 in targets) targets[$1] = targets[$1] ", " $2
      else targets[$1] = $2
      next
    }
    { row($1, $2, ($1 in targets ? targets[$1] : "-")) }
    END {
      for (i = 1; i <= count; i++)
        printf "%-*s  %-*s  %s\n", id_width, ids[i], name_width, names[i], matches[i]
    }
  ' - <(printf '%s\n' "$projects")
)

if [[ ${usage_add_target:-} != true ]]; then
  printf '%s\n' "$table"
  exit 0
fi

project=$(fzf --header-lines=1 --no-multi --accept-nth=1 --prompt 'GCP project > ' <<<"$table")
IFS= read -rp "Target name [$project]: " name
exec mise run add-target --project "$project" -- "${name:-$project}"
