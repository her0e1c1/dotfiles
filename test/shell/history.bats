#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../../home/.config/shell" && pwd)" "$HOME/.config/shell"
  seq -f 'old %g' 3000 >"$HOME/.bash_history"
}

terminal_app_shell() {
  printf '%s\n' 'source /etc/bashrc_Apple_Terminal' 'source ~/.config/shell/profile' >"$BATS_TEST_TMPDIR/rc"
  TERM_PROGRAM=Apple_Terminal TERM_SESSION_ID=bats-session HISTFILE="$HOME/.bash_history" \
    bash --rcfile "$BATS_TEST_TMPDIR/rc" -i 2>/dev/null
}

@test "Terminal.app keeps the shared history after the first command" {
  [[ -r /etc/bashrc_Apple_Terminal ]] || skip "/etc/bashrc_Apple_Terminal exists only on macOS"
  run terminal_app_shell <<'EOF_INPUT'
true
true
echo "histfile=$HISTFILE"
echo "old=$(history | grep -c ' old [0-9]*$')"
EOF_INPUT
  [[ $output == *"histfile=$HOME/.bash_history"* ]] || return
  [[ $output == *"old=3000"* ]]
}

@test "the next prompt recalls a multiline command as one entry without showing its time" {
  : >"$HOME/.bash_history"
  run --separate-stderr env HISTFILE="$HOME/.bash_history" bash --rcfile "$HOME/.config/shell/profile" -i <<'EOF_INPUT'
echo 'line one
line two'
history
EOF_INPUT
  [[ $output == *$'    1  echo \'line one\nline two\''* ]] || return
  [[ $output != *"    2  line two'"* ]]
}
