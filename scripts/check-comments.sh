#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

git -c core.quotePath=false diff --merge-base origin/master --unified=0 --no-color --no-ext-diff \
  --src-prefix=a/ --dst-prefix=b/ -- . ':!*.md' ':!.env.example' ':!home/.config/my/my.toml' |
  awk '
/^diff / { header = 1; next }
header && /^\+\+\+ / {
  file = substr($0, 7)
  sub(/\t$/, "", file)
  mark = file ~ /\.(go|jsonc)$/ ? "//" : file ~ /\.lua$/ ? "--" : file ~ /\.vimrc$/ ? "\"" : "#"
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
  if (index(text, mark) == 1 && text !~ /^(#!\/|# shellcheck |# bats (file|test)_tags=)/) {
    print file ":" line ": " text
    found = 1
  }
  line++
}
END {
  if (found) {
    print "Delete these comments. Say it in a name, a test, a task description, or the commit message."
    exit 1
  }
}
' >&2
