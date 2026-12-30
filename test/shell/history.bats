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

@test "history skips cd, rm, fg, bg and : but keeps other commands that start with those names" {
  : >"$HOME/.bash_history"
  cd -- "$HOME" || return
  run --separate-stderr env HISTFILE="$HOME/.bash_history" bash --rcfile "$HOME/.config/shell/profile" -i <<'EOF_INPUT'
cdk deploy --all
rmdir nothing
fgrep foo /dev/null
cd /tmp
cd /tmp && echo hi
rm -f nothing
rm
: x
fg
bg
history
EOF_INPUT
  diff -u <(printf '    %s  %s\n' 1 'cdk deploy --all' 2 'rmdir nothing' 3 'fgrep foo /dev/null') <(grep -E '^ +[0-9]+  ' <<<"$output")
}

@test "Up recalls the whole command with existing history and both commands survive a restart" {
  export HISTFILE="$HOME/.bash_history" TERM=dumb INPUTRC=/dev/null
  cd -- "$HOME" || return
  printf 'echo old' >"$HISTFILE"
  printf '%s\n' "echo 'first line" "last line'" "echo 'second line" "last line'" |
    bash --rcfile "$HOME/.config/shell/profile" -i
  run -0 --separate-stderr bash --rcfile "$HOME/.config/shell/profile" -i <<<$'history\n\e[A >recalled'
  diff -u <(printf '%s\n' 'second line' 'last line') recalled
  [[ $stderr != *"Mixed history"* ]] || return
  [[ $output == *$'    1  echo old\n    2  echo \'first line\nlast line\'\n    3  echo \'second line\nlast line\'' ]]
}

@test "an append failure leaves the current command in memory" {
  HISTFILE="$HOME/.bash_history" bash --rcfile "$HOME/.config/shell/profile" -i <<'INPUT'
HISTFILE="$HOME/missing/history"
echo unsaved
 history -w "$HOME/in-memory"
INPUT
  grep -Fx 'old 3000' "$HOME/in-memory"
  grep -Fx 'echo unsaved' "$HOME/in-memory"
}

@test "disabling the history file keeps commands in memory" {
  HISTFILE="$HOME/.bash_history" bash --rcfile "$HOME/.config/shell/profile" -i <<'INPUT'
unset HISTFILE
echo private
 history -w "$HOME/in-memory"
INPUT
  grep -Fx 'echo private' "$HOME/in-memory"
  run ! grep -Fx 'echo private' "$HOME/.bash_history"
}

@test "commands typed while the history file is read-only are saved after it becomes writable" {
  HISTFILE="$HOME/.bash_history" bash --rcfile "$HOME/.config/shell/profile" -i <<'INPUT'
 chmod 400 "$HISTFILE"
echo unsaved
 chmod 600 "$HISTFILE"
echo later
 history -w "$HOME/in-memory"
INPUT
  grep -Fx 'echo unsaved' "$HOME/in-memory"
  grep -Fx 'echo unsaved' "$HOME/.bash_history"
}
