#!/usr/bin/env bats

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export TIGRC_SYSTEM='' TIGRC_USER="$BATS_TEST_DIRNAME/../../home/.tigrc"
  mkdir "$HOME" "$tmp/bin"

  cat >"$tmp/bin/code" <<EOF
#!/bin/sh
for arg; do printf '%s/%s\n' "\$PWD" "\$arg"; done >>"$tmp/opened"
EOF
  chmod +x "$tmp/bin/code"
  export PATH="$tmp/bin:$PATH"

  git init -q -b master "$tmp/repo"
  cd -- "$tmp/repo" || return
  git commit -q --allow-empty -m first
  mkdir "sub dir"
  touch "sub dir/b c.txt"
  cd "sub dir" || return
}

run_tig() {
  local tmux=(tmux -S "$tmp/tmux" -f /dev/null) i
  printf '%s\n' "${keys[@]}" :quit >"$tmp/keys"
  env -u TMUX TIG_SCRIPT="$tmp/keys" "${tmux[@]}" new-session -d -x 100 -y 30 \
    "tig $* && touch '$tmp/quit'"
  for ((i = 0; i < 100; i++)); do
    "${tmux[@]}" has-session 2>/dev/null || break
    sleep 0.1
  done
  "${tmux[@]}" capture-pane -p 2>/dev/null && "${tmux[@]}" kill-server
  rm "$tmp/quit"
}

@test ";vs opens a selected file with a space in its path as one file" {
  keys=(":/b c.txt" ";vs")
  run_tig status
  [[ $(<"$tmp/opened") == "$tmp/repo/sub dir/b c.txt" ]]
}

@test ";vs opens no file in a view without one" {
  keys=(";vs" ":view-refs" ";vs")
  run_tig
  [[ ! -s $tmp/opened ]]
}
