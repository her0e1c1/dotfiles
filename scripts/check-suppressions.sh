#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

git -c core.quotePath=false diff 4b825dc642cb6eb9a060e54bf8d69288fbee4904 --unified=0 --no-color --no-ext-diff --no-textconv --text \
  --src-prefix=a/ --dst-prefix=b/ -- . ':!*.md' ':!*.lock' |
  LC_ALL=C awk '
BEGIN {
  markers["golangci-lint"] = "(//|#)[/[:space:]]*no[l]int"
  markers["Ruff and Flake8"] = "no[q]a|ruff:[[:space:]]*(file-)?(ig[n]ore|dis[a]ble)"
  markers["mypy, ty and Pyright"] = "#(.*[^[:alnum:]_])?(type|ty|pyright):[[:space:]]*ig[n]ore([^[:alnum:]_]|$)|@([[:alnum:]_]+[.])*no_type_[c]heck"
  markers["Pylint"] = "pylint:[[:space:]]*dis[a]ble"
  markers["Black and isort"] = "#(.*[^[:alnum:]_])?(fmt|isort):[[:space:]]*(off|on|skip|skip_file)([^[:alnum:]_]|$)"
  markers["YAPF"] = "yapf:[[:space:]]*dis[a]ble"
  markers["ShellCheck"] = "shell[c]heck[[:space:]].*(disable|extended-analysis)="
  markers["zizmor"] = "ziz[m]or:[[:space:]]*ignore"
  markers["Biome"] = "biome-[i]gnore"
  markers["StyLua"] = "sty[l]ua:[[:space:]]*ignore"
  markers["gosec"] = "#[[:space:]]*no[s]ec|gosec:[[:space:]]*dis[a]ble"
  markers["staticcheck"] = "//lint:(file-)?ig[n]ore"
  markers["revive"] = "//[[:space:]]*revive:[d]isable"
}
/^diff / { header = 1; next }
header && /^\+\+\+ / {
  file = substr($0, 7)
  sub(/\t$/, "", file)
  rc = file ~ /(^|\/)\.?shellcheckrc$/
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
  found_here = rc && text ~ /(^|[[:space:]])(disable|extended-analysis)=/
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
