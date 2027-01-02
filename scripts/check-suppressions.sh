#!/usr/bin/env bash
set  -euo pipefail

cd "$(git rev-parse --show-toplevel)"

git -c core.quotePath=false diff 4b825dc642cb6eb9a060e54bf8d69288fbee4904 --unified=0 --no-color --no-ext-diff \
  --src-prefix=a/ --dst-prefix=b/ -- . ':!*.md' ':!*.lock' |
  awk '
BEGIN {
  markers["golangci-lint"] = "(//|#) *no[l]int"
  markers["Ruff and Flake8"] = "no[q]a"
  markers["mypy, ty and Pyright"] = "(type|ty|pyright): *ig[n]ore([^[:alnum:]_]|$)"
  markers["Pylint"] = "pylint: *dis[a]ble"
  markers["Black and isort"] = "(fmt|isort): *(off|on|skip|skip_file)([^[:alnum:]_]|$)"
  markers["YAPF"] = "yapf: *dis[a]ble"
  markers["ShellCheck"] = "shell[c]heck .*disable="
  markers["zizmor"] = "ziz[m]or: *ignore"
  markers["Biome"] = "biome-[i]gnore"
  markers["StyLua"] = "sty[l]ua: *ignore"
  markers["gosec"] = "# *no[s]ec"
  markers["staticcheck"] = "//lint:(file-)?ig[n]ore"
  markers["revive"] = "//revive:[d]isable"
}
/^diff / { header = 1; next }
header && /^\+\+\+ / {
  file = substr($0, 7)
  sub(/\t$/, "", file)
  rc = file ~ /(^|\/)\.shellcheckrc$/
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
  found_here = rc && text ~ /^[[:space:]]*disable=/
  for (tool in markers) {
    if (tolower(text) ~ markers[tool]) {
      found_here = 1
    }
  }
  if (found_here) {
    sub(/^[[:space:]]+/, "", text)
    print file ":" line ": " text
    found = 1
  }
  line++
}
END {
  if (found) {
    print "Remove these linter suppressions and fix the code that the linter reports."
    exit 1
  }
}
' >&2
