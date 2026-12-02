#!/usr/bin/env bash

set -euo pipefail
shopt -s nullglob

skills_dir=.agents/skills
# Use one private staging directory per checkout to prevent concurrent syncs.
read -r checkout_id _ < <(pwd -P | cksum)
stage="${TMPDIR:-/tmp}/dotfiles-skills-$UID-$checkout_id"
staged_skills="$stage/$skills_dir"
previous="$stage/previous"

mkdir -m 700 "$stage"
cleanup() {
  if [[ -d "$previous" && ! -e "$skills_dir" ]]; then
    mv -- "$previous" "$skills_dir" || return
  fi
  rm -rf -- "$stage"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

mkdir -p "$staged_skills"
while read -r source || [[ -n "$source" ]]; do
  [[ -z "$source" || "$source" == \#* ]] && continue
  printf 'Syncing %s\n' "$source"
  (
    cd "$stage"
    # JSON mode exits nonzero even if only some skills fail to install.
    DISABLE_TELEMETRY=1 npx --yes skills@1.9.1 add --agent universal --yes --json -- "$source" </dev/null >/dev/null
  )
done < skills.txt

for skill in myskills/*/; do
  name=${skill%/}
  name=${name##*/}
  link="$staged_skills/$name"
  if [[ -e "$link" || -L "$link" ]]; then
    printf 'External skill conflicts with %s\n' "$skill" >&2
    exit 1
  fi
  ln -s "../../myskills/$name" "$link"
done

mkdir -p .agents
if [[ -e "$skills_dir" || -L "$skills_dir" ]]; then
  mv -- "$skills_dir" "$previous"
fi
mv -- "$staged_skills" "$skills_dir"
