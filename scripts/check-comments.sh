#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

git -c core.quotePath=false diff 4b825dc642cb6eb9a060e54bf8d69288fbee4904 --unified=0 --no-color --no-ext-diff \
  --src-prefix=a/ --dst-prefix=b/ -- . ':!*.md' ':!*.lock' ':!*.env.example' |
  awk '
/^diff / { header = 1; next }
header && /^\+\+\+ / {
  file = substr($0, 7)
  sub(/\t$/, "", file)
  mark = file ~ /\.(go|jsonc)$/ ? "//" : file ~ /\.lua$/ ? "--" : file ~ /\.vimrc$/ ? "\"" : "#"
  cheats = file ~ /^(gcp\/shell\.bash|test\/scripts\/cheatsheets\.bats|home\/\.(inputrc|tigrc|tmux\.conf)|home\/\.config\/shell\/(profile|completion\.sh)|neovim\/nvim\/(after\/ftplugin\/(markdown|netrw)|lua\/custom\/dashboard|lua\/plugins\/(flash|snacks))\.lua)$/
  next
}
/^@@ / {
  header = 0
  split($3, range, /[+,]/)
  line = range[2]
  next
}
header || !/^\+/ { next }
{
  text = substr($0, 2)
  sub(/^[[:space:]]+/, "", text)
  if (file ~ /\.py$/ && tolower(text) ~ /#[[:space:]]*((ruff|flake8):[[:space:]]*)?noqa/) {
    print file ":" line ": " text
    suppressed = 1
  } else if (index(text, mark) == 1 && text !~ /^(#!\/|# shellcheck |# bats (file|test)_tags=|\/\/go:embed )/ && !(cheats && text ~ /^(#|--) CHEATS: /)) {
    print file ":" line ": " text
    found = 1
  }
  line++
}
END {
  if (found) print "Delete these comments. Say it in a name, a test, a task description, or the commit message."
  if (suppressed) print "Remove noqa. Fix the code so that the linter passes."
  if (found || suppressed) exit 1
}
' >&2
