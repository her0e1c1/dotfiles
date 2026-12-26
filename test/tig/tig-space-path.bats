#!/usr/bin/env bats

# Press . and ;df in Tig on paths with a space. The shell split these paths, so . opened the
# neighbor "sub" and ;df showed an empty diff.

# `run !` needs this version.
bats_require_minimum_version 1.5.0

setup() {
  # Git prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  # Ignore the user's Git and Tig settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export TIGRC_SYSTEM='' TIGRC_USER="$BATS_TEST_DIRNAME/../../home/.tigrc"
  mkdir "$HOME"

  # The keys start the real Tig, and the tig they start records where it runs and what it reads.
  real_tig=$(command -v tig)
  mkdir "$tmp/bin"
  cat >"$tmp/bin/tig" <<EOF
#!/bin/sh
pwd >'$tmp/cwd'
[ -t 0 ] || cat >'$tmp/stdin'
EOF
  chmod +x "$tmp/bin/tig"

  git init -q -b master "$tmp/repo"
  cd -- "$tmp/repo" || return
  mkdir sub "sub dir"
  echo a >sub/a.txt
  echo old >"sub dir/b c.txt"
  git add .
  git commit -q -m first
  echo new >"sub dir/b c.txt"
  echo a2 >sub/a.txt
  git commit -q -am second
}

# Runs the real Tig with the view $1 and the keys in the other arguments. Tig reads the keys from
# TIG_SCRIPT, but it needs a terminal, which tmux gives it on a server of its own.
press() {
  local tmux=(tmux -S "$tmp/tmux" -f /dev/null) view=$1 i
  shift
  printf '%s\n' "$@" :quit >"$tmp/keys"
  env -u TMUX TIG_SCRIPT="$tmp/keys" PATH="$tmp/bin:$PATH" "${tmux[@]}" new-session -d -x 100 -y 30 \
    "'$real_tig' $view"
  for ((i = 0; i < 100; i++)); do
    "${tmux[@]}" has-session 2>/dev/null || break
    sleep 0.1
  done
  "${tmux[@]}" capture-pane -p 2>/dev/null && "${tmux[@]}" kill-server
  # The file is missing when Tig hangs or rejects a key before it starts the other tig.
  [[ -f "$tmp/cwd" ]]
}

@test ". opens tig in the directory with a space, not in its neighbor" {
  press "" t ":/sub dir$" "<Enter>" .
  [[ "$(cat "$tmp/cwd")" == "$tmp/repo/sub dir" ]]
}

@test ". opens tig in a directory without a space" {
  press "" t ":/sub$" "<Enter>" .
  [[ "$(cat "$tmp/cwd")" == "$tmp/repo/sub" ]]
}

@test ";df shows the diff of the selected file with a space" {
  press "" t ":/sub dir$" "<Enter>" ":/b c.txt$" ";df" "HEAD~1<Enter>"
  grep -qx -- "+new" "$tmp/stdin"
  run ! grep -q "a.txt" "$tmp/stdin"
}

@test ";df shows the diff of the selected file without a space" {
  press "" t ":/sub$" "<Enter>" ":/a.txt$" ";df" "HEAD~1<Enter>"
  grep -qx -- "+a2" "$tmp/stdin"
  run ! grep -q "b c.txt" "$tmp/stdin"
}

@test ";df without a selected file shows the diff of every file" {
  press "" ";df" "HEAD~1<Enter>"
  grep -qx -- "+new" "$tmp/stdin"
  grep -qx -- "+a2" "$tmp/stdin"
}
