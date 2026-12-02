#!/usr/bin/env bash

set -euo pipefail

checkout=$(pwd -P)
home_links=("$HOME/.agents/skills" "$HOME/.claude/skills")
for link in "${home_links[@]}"; do
  if [[ -e "$link" && ! -L "$link" ]]; then
    printf 'Cannot link skills: %s already exists and is not a symbolic link\n' "$link" >&2
    exit 1
  fi
done

# Use one private staging directory per checkout to prevent concurrent syncs.
read -r checkout_id _ < <(printf '%s\n' "$checkout" | cksum)
stage="${TMPDIR:-/tmp}/dotfiles-skills-$UID-$checkout_id"
staged_skills="$stage/.agents/skills"

mkdir -m 700 "$stage"
trap 'rm -rf -- "$stage"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
mkdir -p "$staged_skills"

(
  cd "$stage"
  while read -r source || [[ -n "$source" ]]; do
    [[ -z "$source" || "$source" == \#* ]] && continue
    printf 'Syncing %s\n' "$source"
    # JSON mode exits nonzero even if only some skills fail to install.
    DISABLE_TELEMETRY=1 npx --yes skills@1.9.1 add --agent universal --yes --json -- "$source" </dev/null >/dev/null
  done
) < skills.txt

for skill in myskills/*; do
  [[ -d "$skill" ]] || continue
  ln -s "../../$skill" "$staged_skills/"
done

mkdir -p .agents
rm -rf -- .agents/skills
mv -- "$staged_skills" .agents/skills

for link in "${home_links[@]}"; do
  mkdir -p "${link%/*}"
  ln -sfn "$checkout/.agents/skills" "$link"
done

# Install pstack with Claude Code's plugin manager so its agents load too and
# `claude plugin update` can track new releases.
if ! command -v claude >/dev/null; then
  printf 'Skipping Claude Code plugins: claude command not found\n' >&2
  exit 0
fi
# Each command is a no-op when the marketplace or plugin is already present.
claude plugin marketplace add cursor/plugins
claude plugin marketplace update cursor-plugins
claude plugin install pstack@cursor-plugins --scope user
claude plugin update pstack@cursor-plugins --scope user
