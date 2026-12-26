#!/usr/bin/env bash
set -euo pipefail

# Task descriptions, usage, --help and command messages explain behavior. A new Markdown page or a
# long README fails this check, so that explanation does not pile up again.
cd "$(git rev-parse --show-toplevel)"
max=250

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  case $file in
  README.md | config/keyboard/README.md) ;;
  # Instructions for agents.
  AGENTS.md | */AGENTS.md | .claude/skills/* | home/.agents/skills/*) ;;
  # Each cheatsheet is named, so that a new page cannot hide in this directory.
  docs/cheatsheets/README.md | docs/cheatsheets/btop.md | docs/cheatsheets/chrome-devtools.md) ;;
  docs/cheatsheets/hhkb.md | docs/cheatsheets/karabiner.md | docs/cheatsheets/nvim.md) ;;
  docs/cheatsheets/shell-cli.md | docs/cheatsheets/tig.md | docs/cheatsheets/tmux.md) ;;
  *)
    echo "$file is a new Markdown page. Delete it, and explain behavior in a task description or --help." >&2
    status=1
    ;;
  esac
  [[ ${file##*/} == README.md ]] || continue
  words=$(($(wc -w <"$file")))
  if ((words > max)); then
    echo "$file has $words words, over $max. Cut it, and explain behavior in a task description or --help." >&2
    status=1
  fi
done < <(git ls-files -z -- '*.md')
exit "$status"
