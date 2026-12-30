#!/usr/bin/env bash

setup_tmux() {
  unset TMUX TMUX_PANE
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME REAL_TMUX SHELL="$BASH"
  HOME=$(pwd -P)
  REAL_TMUX=$(command -v tmux)
  mkdir bin
  cat >bin/tmux <<'SH'
#!/bin/bash
exec "$REAL_TMUX" -f /dev/null -S "$HOME/tmux" "$@"
SH
  chmod +x bin/tmux
  export PATH="$HOME/bin:$PATH"
}

teardown() {
  "$REAL_TMUX" -S "$BATS_TEST_TMPDIR/driver" kill-server 2>/dev/null || true
  "$REAL_TMUX" -S "$BATS_TEST_TMPDIR/tmux" kill-server 2>/dev/null || true
}
