#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
base=$(git merge-base origin/master HEAD)
diff=(git -c core.quotePath=false diff --no-color --no-ext-diff --unified=0 --src-prefix=a/ --dst-prefix=b/)

{
  "${diff[@]}" "$base"
  git ls-files -z --others --exclude-standard | while IFS= read -r -d '' file; do
    "${diff[@]}" --no-index -- /dev/null "$file" || [[ $? == 1 ]]
  done
} | awk '
function trim(s) {
  sub(/^[[:space:]]+/, "", s)
  sub(/[[:space:]]+$/, "", s)
  return s
}

function leader(path, first) {
  if (path == "home/.config/my/my.toml") return ""
  if (path ~ /\.(go|jsonc)$/) return "//"
  if (path ~ /\.lua$/) return "--"
  if (path ~ /(^|\/)\.vimrc$/) return "\""
  if (path ~ /\.(sh|bash|bats|toml|ya?ml|env)$/ || first ~ /^#!/) return "#"
  if (path ~ /(^|\/)(Dockerfile|\.bashrc|profile|\.gitconfig|\.gitignore[^\/]*|\.tmux\.conf|\.tigrc|\.inputrc|\.shellcheckrc)$/) return "#"
  return ""
}

function body(t) {
  sub(/^(#+|\/\/+|--+|"+)/, "", t)
  return trim(t)
}

function directive(t) {
  return t ~ /^#[[:space:]]*(shellcheck[[:space:]]|bats[[:space:]]+(file|test)_tags=|syntax=|zizmor:|yaml-language-server:)/ ||
    t ~ /^(#|\/\/)(MISE|USAGE)[[:space:]]/ || t ~ /^#:schema[[:space:]]/ || t ~ /^\/\/go:/ ||
    t ~ /^--[[:space:]]*stylua:/ || t ~ /^---@/ || body(t) ~ /^(vi|vim|nvim|ex):/ || t ~ /-\*-.*-\*-/
}

function heredocs(t,   rest, word) {
  rest = t
  while (match(rest, /<<-?[[:space:]]*[\\"'\'']?[A-Za-z_][A-Za-z0-9_]*/)) {
    word = substr(rest, RSTART + 2, RLENGTH - 2)
    if (RSTART == 1 || substr(rest, RSTART - 1, 1) != "<") {
      sub(/^-?[[:space:]]*[\\"'\'']?/, "", word)
      queue[++nqueue] = word
    }
    rest = substr(rest, RSTART + RLENGTH)
  }
}

function check(   first, line, n, t) {
  if ((getline first < path) <= 0) return
  close(path)
  lead = leader(path, first)
  if (lead == "") return
  n = nqueue = 0
  head = 1
  while ((getline line < path) > 0) {
    t = trim(line)
    if (++n == 1 && t ~ /^#!/) continue
    if (nqueue) {
      if (t == queue[head] && ++head > nqueue) {
        nqueue = 0
        head = 1
      }
      continue
    }
    if (index(t, lead) == 1) {
      if ((path SUBSEP n) in added && !directive(t) && (body(t) == "" || !(body(t) in removed))) {
        print path ":" n ": " t
        failed = 1
      }
      continue
    }
    if (lead == "#") heredocs(t)
  }
  close(path)
}

/^diff / { header = 1; next }
header && /^\+\+\+ / {
  path = substr($0, 5)
  if (path != "/dev/null") {
    path = substr(path, 3)
    if (!(path in seen)) paths[++npaths] = path
    seen[path]
  }
  next
}
/^@@ / {
  header = 0
  match($0, /\+[0-9]+/)
  n = substr($0, RSTART + 1, RLENGTH - 1)
  next
}
header { next }
/^\+/ { added[path SUBSEP n++]; next }
/^-/ { removed[body(trim(substr($0, 2)))] }

END {
  for (i = 1; i <= npaths; i++) {
    path = paths[i]
    check()
  }
  if (failed) {
    print "Delete these comments. Say it in a name, a test, a task description, or the commit message."
    exit 1
  }
}
' >&2
