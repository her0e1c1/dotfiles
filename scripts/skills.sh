#!/usr/bin/env bash

set -euo pipefail
shopt -s nullglob

skills_dir=.agents/skills
managed_dir=.agents/.managed-skills
staging_dir=.agents/.skills-sync
staged_skills="$staging_dir/.agents/skills"

# Creating the staging directory also prevents concurrent syncs in this checkout.
if ! mkdir "$staging_dir"; then
  printf 'Could not start skills sync in %s\n' "$staging_dir" >&2
  exit 1
fi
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

for skill in "$staged_skills"/*; do
  name=${skill##*/}
  link="$skills_dir/$name"
  if [[ -e "$link" || -L "$link" ]]; then
    if [[ ! -L "$link" || $(readlink "$link") != "../.managed-skills/$name" ]]; then
      printf 'Skill name conflicts with an existing entry: %s\n' "$link" >&2
      exit 1
    fi
  fi
done

mkdir -p "$skills_dir"
rm -rf -- "$managed_dir"
mv -- "$staged_skills" "$managed_dir"

for link in "$skills_dir"/*; do
  name=${link##*/}
  if [[ -L "$link" && $(readlink "$link") == "../.managed-skills/$name" && ! -e "$link" ]]; then
    rm -- "$link"
  fi
done

for skill in "$managed_dir"/*; do
  name=${skill##*/}
  if [[ ! -L "$skills_dir/$name" ]]; then
    ln -s "../.managed-skills/$name" "$skills_dir/$name"
  fi
done
