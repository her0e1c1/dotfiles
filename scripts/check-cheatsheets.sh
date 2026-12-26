#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
profile=home/.config/shell/profile
status=0

check() {
  while IFS= read -r name; do
    grep -qF -e "\`$name\`" -e "\`$name " "$1" || {
      echo "$2: $name is missing from $1" >&2
      status=1
    }
  done
}

readline_keys() {
  sed -nE "s/^[[:blank:]]*(bind (-x )?')?\"([^\"]+)\":.*/\3/p" "$1" |
    sed -E -e 's/^\\e[[O]A$/Up/' -e 's/^\\e[[O]B$/Down/' -e 's/^\\e\[Z$/Shift-Tab/' -e 's/^\\e(.)$/Alt-\1/' \
      -e 's/^\\C-(.)(.+)$/Ctrl-\1 \2/' -e 's/^\\C-(.)$/Ctrl-\1/'
}

check docs/cheatsheets/tmux.md home/.tmux.conf < <(awk '
  /^set.* prefix / { prefix = $NF " " }
  /^bind/ { root = 0; for (i = 2; $i ~ /^-/; i++) root = root || $i == "-n"; print (root ? "" : prefix) $i }
' home/.tmux.conf)
check docs/cheatsheets/tig.md home/.tigrc < <(awk '$1 == "bind" { print $3 }' home/.tigrc)
check docs/cheatsheets/shell-cli.md "$profile" < <(sed -nE 's/^[[:blank:]]*alias ([^=]+)=.*/\1/p' "$profile")
check docs/cheatsheets/shell-cli.md "$profile" < <(readline_keys "$profile")
completion=home/.config/shell/completion.sh
check docs/cheatsheets/shell-cli.md "$completion" < <(readline_keys "$completion")
check docs/cheatsheets/shell-cli.md home/.inputrc < <(readline_keys home/.inputrc)
exit "$status"
