#!/usr/bin/env bash
# Writes docs/cheatsheets/ from the "CHEATS: <description>" comment above each binding in the config
# files, and from Karabiner's rule descriptions. With --check, fails when the pages there differ.
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
dir=docs/cheatsheets

# "<page> <source> <kind>". rows reads each kind. The index lists the pages in this order.
sources=(
  "karabiner.md home/.config/karabiner/karabiner.json karabiner"
  "nvim.md neovim/nvim/lua/plugins/snacks.lua lua"
  "nvim.md neovim/nvim/lua/plugins/flash.lua lua"
  "nvim.md neovim/nvim/after/ftplugin/netrw.lua lua"
  "nvim.md neovim/nvim/lua/custom/dashboard.lua lua"
  "shell-cli.md home/.config/shell/profile shell"
  "shell-cli.md home/.config/shell/completion.sh shell"
  "shell-cli.md home/.inputrc readline"
  "tig.md home/.tigrc tig"
  "tmux.md home/.tmux.conf tmux"
)

# Usage: rows <kind> <file>
# Prints "<description>\t<key>\t<key>..." for each CHEATS: comment. The comment covers the binding
# lines right below it. Fails, naming the line, on a tmux, tig or readline binding or a shell alias
# with no comment. Shell functions and Neovim keymaps are listed only when they have one.
rows() {
  if [[ $1 == karabiner ]]; then
    jq -r '.profiles[]
      | (.simple_modifications[]? | ["`" + ([.to[].key_code] | join("`, `")) + "`", .from.key_code]),
        (.complex_modifications.rules[]?
          | [.description] + [.manipulators[].from | (.modifiers.mandatory // []) + [.key_code] | join("+")])
      | @tsv' "$2"
    return
  fi
  awk -v kind="$1" '
    function fail(line, message) {
      printf "%s:%d: %s\n", FILENAME, line, message > "/dev/stderr"
      status = 1
    }
    function quoted(s) { return match(s, /"[^"]*"/) ? substr(s, RSTART + 1, RLENGTH - 2) : "" }
    # Names readline keys: \ei is Alt-i, \C-xr is Ctrl-x r, \e[A is Up.
    function readline(s) {
      if (s ~ /^\\e[[O]A$/) return "Up"
      if (s ~ /^\\e[[O]B$/) return "Down"
      if (s == "\\e[Z") return "Shift-Tab"
      if (s ~ /^\\e.$/) return "Alt-" substr(s, 3)
      if (s ~ /^\\C-..+$/) return "Ctrl-" substr(s, 4, 1) " " substr(s, 5)
      if (s ~ /^\\C-.$/) return "Ctrl-" substr(s, 4)
      return s == "TAB" ? "Tab" : s
    }
    # Sets keys to the tab-separated keys of a binding line, and required to whether the binding
    # needs a CHEATS: comment.
    function read_keys(  root, i, q, s) {
      keys = ""
      required = 1
      if (kind == "tmux" && $1 ~ /^bind(-key)?$/) {
        # -n binds in the root table, which needs no prefix.
        for (i = 2; $i ~ /^-/; i++) root = root || $i == "-n"
        keys = (root ? "" : prefix " ") $i
      } else if (kind == "tig" && $1 == "bind" && $4 != "none") {
        keys = $2 ":" $3
      } else if (kind == "shell" && $1 == "alias") {
        keys = $2
        sub(/=.*/, "", keys)
      } else if (kind == "shell" && $1 == "bind") {
        keys = readline(quoted($0))
      } else if (kind == "readline" && /^("|[[:alpha:]-]+:)/) {
        keys = readline(/^"/ ? quoted($0) : substr($1, 1, length($1) - 1))
      } else {
        required = 0
        if (kind == "shell" && /^[[:blank:]]*[[:alnum:]_]+\(\)/) {
          keys = $1
          sub(/\(.*/, "", keys)
        } else if (kind == "lua" && match($0, /key = "/)) {
          keys = quoted(substr($0, RSTART))
        } else if (kind == "lua" && /^[[:blank:]]*pair\("/) {
          split($0, q, "\"")
          keys = "<leader>" q[2] "\t<leader>" q[4]
        } else if (kind == "lua" && /^[[:blank:]]*(\{ *"|"[^"]*",$|remap\("|vim\.keymap\.set\()/) {
          s = $0
          sub(/vim\.keymap\.set\("[^"]*", */, "", s)
          keys = quoted(s)
        }
      }
    }
    function flush() {
      if (description != "" && row == "") fail(marker, "CHEATS: comment above no binding")
      if (row != "") print description row
      description = row = ""
      split("", seen)
    }
    /^[[:blank:]]*(#|--) CHEATS:/ {
      flush()
      description = $0
      sub(/^[^:]*: */, "", description)
      marker = FNR
      if (description == "") fail(marker, "CHEATS: comment with no description")
      next
    }
    BEGIN { prefix = "C-b" }
    kind == "tmux" && /^set.* prefix / { prefix = $NF }
    {
      read_keys()
      if (keys == "") {
        flush()
      } else if (description == "") {
        if (required) fail(FNR, "binding with no CHEATS: comment above it")
      } else {
        n = split(keys, key, "\t")
        for (i = 1; i <= n; i++) if (!(key[i] in seen)) {
          seen[key[i]]
          row = row "\t" key[i]
        }
      }
    }
    END {
      flush()
      exit status
    }
  ' "$2"
}

# Turns rows into Markdown table rows, with each key as code.
table() {
  awk -F '\t' '{
    gsub(/\|/, "\\|")
    keys = ""
    for (i = 2; i <= NF; i++) keys = keys (i > 2 ? ", " : "") "`" $i "`"
    print "| " keys " | " $1 " |"
  }'
}

out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
status=0
for source in "${sources[@]}"; do
  read -r page file kind <<<"$source"
  if [[ ! -e $out/$page ]]; then
    printf '# %s\n\n<!-- Generated by scripts/generate-cheatsheets.sh. Do not edit. -->\n' "${page%.md}" >"$out/$page"
  fi
  printf '\n## [%s](../../%s)\n\n| Key | Description |\n| --- | --- |\n' "$file" "$file" >>"$out/$page"
  rows "$kind" "$file" | table >>"$out/$page" || status=1
done
{
  printf '# Cheatsheets\n\n<!-- Generated by scripts/generate-cheatsheets.sh. Do not edit. -->\n\n'
  printf '| Page | Sources |\n| --- | --- |\n'
  printf '%s\n' "${sources[@]}" | awk '
    !($1 in files) { pages[++n] = $1 }
    { files[$1] = files[$1] (files[$1] == "" ? "" : ", ") "`" $2 "`" }
    END { for (i = 1; i <= n; i++) printf "| [%s](%s) | %s |\n", pages[i], pages[i], files[pages[i]] }
  '
} >"$out/README.md"
((status == 0)) || exit 1

for page in "$out"/*.md; do
  biome format --stdin-file-path="$dir/${page##*/}" <"$page" >"$page.formatted"
  mv "$page.formatted" "$page"
done

if [[ ${1:-} == --check ]]; then
  diff -ru "$dir" "$out" >&2 || {
    echo "$dir differs from the CHEATS: comments. Run mise run markdown:cheatsheet-generate." >&2
    exit 1
  }
else
  mkdir -p "$dir"
  rm -f "${dir:?}"/*
  cp "$out"/*.md "$dir"
fi
