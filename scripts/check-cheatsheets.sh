#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# Prints the tmux bindings as the cheatsheet writes them: `M-u h` for the prefix table, `M-j`
# for -n (the root table).
tmux_keys() {
  awk '
    ($1 == "set" || $1 == "set-option") && $(NF - 1) == "prefix" { prefix = $NF }
    $1 == "bind" || $1 == "bind-key" {
      root = 0
      for (i = 2; $i ~ /^-/; i++) {
        if ($i == "-n") root = 1
        else if ($i != "-r") { print FILENAME ": unsupported bind flag " $i > "/dev/stderr"; exit 1 }
      }
      print (root ? "" : prefix " ") $i
    }
  ' "$1"
}

tig_keys() { awk '$1 == "bind" { print $3 }' "$1"; }

aliases() { sed -nE 's/^[[:blank:]]*alias ([^=]+)=.*/\1/p' "$1"; }

# Prints the readline bindings of `bind` lines in a shell file and `"key": action` lines in an
# inputrc, renamed to the cheatsheet's names: \ei is Alt-i, \C-xr is Ctrl-x r, \e[A is Up.
readline_keys() {
  sed -nE "s/^[[:blank:]]*(bind (-x )?')?\"([^\"]+)\":.*/\3/p" "$1" |
    sed -E -e 's/^\\e[[O]A$/Up/' -e 's/^\\e[[O]B$/Down/' -e 's/^\\e(.)$/Alt-\1/' \
      -e 's/^\\C-(.)(.+)$/Ctrl-\1 \2/' -e 's/^\\C-(.)$/Ctrl-\1/'
}

# Reads names from stdin and fails for each one that no code span on the page shows. A span
# counts when it is the name, or the name followed by arguments, as in `cd [path]`.
check() {
  awk -F'`' -v page="$1" -v file="$2" '
    FILENAME == page { for (i = 2; i <= NF; i += 2) spans[++n] = $i; next }
    {
      for (i = 1; i <= n; i++) if (spans[i] == $0 || index(spans[i], $0 " ") == 1) next
      print file ": " $0 " is missing from " page > "/dev/stderr"
      missing = 1
    }
    END { exit missing }
  ' "$1" -
}

status=0
tmux_keys home/.tmux.conf | check docs/cheatsheets/tmux.md home/.tmux.conf || status=1
tig_keys home/.tigrc | check docs/cheatsheets/tig.md home/.tigrc || status=1
aliases home/.config/shell/profile | check docs/cheatsheets/shell-cli.md home/.config/shell/profile || status=1
readline_keys home/.config/shell/profile | check docs/cheatsheets/shell-cli.md home/.config/shell/profile || status=1
readline_keys home/.inputrc | check docs/cheatsheets/shell-cli.md home/.inputrc || status=1
exit "$status"
