#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/my home"
  export PATH="$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  export EDITOR="$HOME/editor"
  settings="$HOME/.config/my/my.toml"
  mkdir -p "$HOME/.config/my"
  cd -- "$HOME" || return
  cat >editor <<'SH'
#!/bin/bash
printf '%s\n' "$@" >opened
exit "${result:-0}"
SH
  chmod +x editor
}

@test "my config rejects unknown actions and extra arguments" {
  touch "$settings"
  run -2 my config other
  run -2 my config edit extra
  [[ ! -e opened ]]
}

@test "my config and my config edit pass the linked settings path to the editor and return its exit code" {
  touch source.toml
  ln -s "$HOME/source.toml" "$settings"
  result=42 run -42 my config edit
  diff -u <(printf '%s\n' "$settings") opened
  local name
  for name in config c; do
    rm opened
    result=42 run -42 my "$name"
    diff -u <(printf '%s\n' "$settings") opened
  done
  [[ ! -e .recent_files ]]
}

@test "my config edit in Bash can open malformed TOML without reading settings" {
  echo 'ip_timeout =' >"$settings"
  eval "$(my init bash)"
  run -0 --separate-stderr my config edit
  [[ -z $stderr && ! -e .recent_files ]]
  diff -u <(printf '%s\n' "$settings") opened
}

@test "my config edit asks for a missing file without creating it or opening the editor" {
  run -1 --separate-stderr my config edit
  [[ -z $output && $stderr == 'Please create ~/.config/my/my.toml first.' ]]
  [[ ! -e $settings && ! -e opened ]]
}
