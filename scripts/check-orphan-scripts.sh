#!/usr/bin/env bash
set -euo pipefail

# Every file in a scripts/ directory needs a caller: a mise task, a workflow, scripts/targets.toml,
# another script, or a skill's SKILL.md. A README only describes a file and never runs it, so other
# Markdown does not count as a caller.
cd "$(git rev-parse --show-toplevel)"
status=0
while IFS= read -r -d '' file; do
  # Callers name a file by its path below scripts/, such as lib/common.sh or mysql/backup.sh. The
  # character before the path must not belong to a file name, so sync.sh does not match auto-sync.sh.
  rel=${file##*scripts/}
  pattern="(^|[^[:alnum:]_.-])$(sed 's/[][\.*^$+?(){}|]/\\&/g' <<<"$rel")"
  git grep -qE -e "$pattern" -- . ":(exclude)$file" ':(exclude)*.md' ||
    git grep -qE -e "$pattern" -- ':(glob)**/SKILL.md' ||
    {
      echo "$file: nothing runs or reads it. Call it from a mise task, a workflow, scripts/targets.toml, another script, or a SKILL.md, or delete it." >&2
      status=1
    }
done < <(git ls-files -z -- ':(glob)**/scripts/**')
exit "$status"
