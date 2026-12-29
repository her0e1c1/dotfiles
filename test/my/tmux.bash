#!/usr/bin/env bash

setup_tmux() {
  unset TMUX TMUX_PANE GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME REAL_TMUX SHELL="$BASH" my="$BATS_TEST_DIRNAME/../../my/bin/my"
  HOME=$(pwd -P)
  REAL_TMUX=$(command -v tmux)
  mkdir bin
  cat >bin/tmux <<'SH'
#!/bin/bash
exec "$REAL_TMUX" -f /dev/null -S "$HOME/tmux" "$@"
SH
  cat >bin/fzf <<'SH'
#!/bin/bash
printf '%s\n' "$@" >"$HOME/args"
cat >"$HOME/candidates"
[[ -f "$HOME/selection" ]] || exit 130
cat "$HOME/selection"
SH
  cat >bin/pbcopy <<'SH'
#!/bin/bash
cat >"$HOME/clipboard"
SH
  chmod +x bin/{tmux,fzf,pbcopy}
  export PATH="$HOME/bin:$PATH"
}

teardown() {
  "$REAL_TMUX" -S "$BATS_TEST_TMPDIR/driver" kill-server 2>/dev/null || true
  "$REAL_TMUX" -S "$BATS_TEST_TMPDIR/tmux" kill-server 2>/dev/null || true
}

tmux_client() {
  "$REAL_TMUX" -S "$HOME/driver" -f /dev/null new-session -d env -u TMUX -u TMUX_PANE "$@"
}

wait_for_client() {
  local i field
  case "$1" in
  %*) field=pane_id ;;
  \$*) field=session_id ;;
  *) field=session_name ;;
  esac
  for ((i = 0; i < 100; i++)); do
    [[ $(tmux list-clients -F "#{${field}}" 2>/dev/null) == "$1" ]] && return
    sleep 0.05
  done
  echo "Expected a client on $field $1"
  tmux list-clients
  return 1
}

wait_for_path() {
  local i
  for ((i = 0; i < 100; i++)); do
    tmux list-panes -a -F '#{pane_current_path}' | grep -Fxq -- "$1" && return
    sleep 0.05
  done
  echo "Expected a pane in $1"
  tmux list-panes -a -F '#{pane_id} #{pane_current_path}'
  return 1
}
