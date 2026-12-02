#!/usr/bin/env bash

set -euo pipefail
shopt -s nullglob

skills_dir=.agents/skills
managed_dir=.agents/.managed-skills
staging_dir=.agents/.skills-sync
staged_skills="$staging_dir/$skills_dir"
managed_target="../${managed_dir##*/}"

# Creating the staging directory also prevents concurrent syncs.
mkdir "$staging_dir"
trap 'rm -rf -- "$staging_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

mkdir -p "$staged_skills"
while read -r source || [[ -n "$source" ]]; do
  [[ -z "$source" || "$source" == \#* ]] && continue
  printf 'Syncing %s\n' "$source"
  (
    cd "$staging_dir"
    # Universal installs only into the shared .agents/skills directory.
    # JSON mode exits nonzero even if only some of the requested skills fail.
    DISABLE_TELEMETRY=1 npx --yes skills@1.9.1 add --agent universal --yes --json -- "$source" </dev/null >/dev/null
  )
done < skills.txt

new_links=()
for skill in "$staged_skills"/*; do
  name=${skill##*/}
  link="$skills_dir/$name"
  target="$managed_target/$name"
  if [[ ! -e "$link" && ! -L "$link" ]]; then
    new_links+=("$target")
  elif [[ ! -L "$link" || $(readlink "$link") != "$target" ]]; then
    printf 'Skill name conflicts with an existing entry: %s\n' "$link" >&2
    exit 1
  fi
done

mkdir -p "$skills_dir"
rm -rf -- "$managed_dir"
mv -- "$staged_skills" "$managed_dir"

for link in "$skills_dir"/*; do
  if [[ -L "$link" && ! -e "$link" && $(readlink "$link") == "$managed_target/${link##*/}" ]]; then
    rm -- "$link"
  fi
done

if (( ${#new_links[@]} )); then
  ln -s -- "${new_links[@]}" "$skills_dir"
fi
