#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load profile

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  setup_my_profile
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

@test "after explicit migration Up recalls whole multiline commands across restarts" {
  export HISTFILE="$HOME/.bash_history" TERM=dumb INPUTRC=/dev/null
  cd -- "$HOME" || return
  printf 'echo old' >"$HISTFILE"
  "$HOME/.local/bin/my" hc clean --startup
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

profile_history() {
  export HISTFILE="$HOME/shared history" HOMEBREW_PREFIX="$HOME/empty"
  cd -- "$HOME" || return
  echo 'echo unwanted' >"$HISTFILE"
}

saved_commands() {
  grep -Evx '#[0-9]+' "${1:-$HISTFILE}"
}

@test "the linked profile registers completion and finds history after changing directories" {
  profile_history
  run -0 --separate-stderr /bin/bash --rcfile "$HOME/.config/shell/profile" -ic '
    complete -p my && builtin cd / && my hc list unwanted'
  [[ $output == *"complete -F __complete_my my"* && ${lines[-1]} == 'echo unwanted' ]]
}

@test "the next prompt reloads edited commands and records both spellings of edit" {
  profile_history
  cat >.local/bin/edit <<'SH'
#!/bin/bash
grep -Fxv -e '#0' -e 'echo unwanted' "$1" >saved && mv saved "$1"
SH
  chmod +x .local/bin/edit
  printf '%s\n' 'echo keep' ' EDITOR=edit' 'my hc edit' 'my history command edit ' ' history -w after' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my hc edit' 'my history command edit ') <(saved_commands)
  diff -u "$HISTFILE" after
}

@test "starting interactive Bash leaves undated history untouched" {
  profile_history
  cp "$HISTFILE" original
  bash --rcfile "$HOME/.config/shell/profile" -i </dev/null 2>shell.log
  cmp original "$HISTFILE"
}

@test "explicit --startup keeps a few duplicates and the next prompt reloads cleaned history" {
  profile_history
  printf '#1\n%s\n' 'echo one' 'echo two' 'echo one ' 'my hc clean --startup' 'echo three' >"$HISTFILE"
  printf '%s\n' \
    ' history -w start' 'echo two' 'my hc clean --startup ' ' history -w short' \
    'echo one' 'my history command clean ' ' history -w after' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo one' 'echo two' 'echo one ' 'my hc clean --startup' 'echo three') <(saved_commands start)
  diff -u <(
    saved_commands start
    printf '%s\n' 'echo two' 'my hc clean --startup '
  ) <(saved_commands short)
  diff -u <(printf '%s\n' 'echo three' 'echo two' 'my hc clean --startup' 'echo one' 'my history command clean ') <(saved_commands)
  diff -u "$HISTFILE" after
}

@test "a failed prompt hook leaves cd, completion and history usable until recording can resume" {
  profile_history
  mkdir visited
  touch .config/my
  printf '%s\n' '#1' 'echo one' '#2' 'echo one' >"$HISTFILE"
  cp "$HISTFILE" original
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err <<'INPUT'
cd "$HOME/visited"; echo "cd=$?"
COMP_WORDS=(my info ip ""); COMP_CWORD=3; __complete_my; echo "choices=${COMPREPLY[*]}"
rm "$HOME/.config/my"
pwd
INPUT
  [[ $(grep -c '\.config/my: not a directory' shell.err) == 1 ]]
  grep -Fx cd=0 shell.out
  grep -Fx 'choices=global local' shell.out
  cmp original <(head -4 "$HISTFILE")
  [[ $(<.config/my/dirs) == "$HOME/visited" ]]
}

@test "the next prompt records fresh commands and visits after purge" {
  profile_history
  mkdir .config/my
  echo /old >.config/my/dirs
  printf '%s\n' 'echo old' 'my h purge <<<y' 'echo fresh' ' history -w after' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(echo 'echo fresh') <(saved_commands)
  diff -u "$HISTFILE" after
  diff -u <(echo "$PWD") .config/my/dirs
}

@test "prompt refresh keeps history queries and drops deleted commands" {
  profile_history
  "$HOME/.local/bin/my" hc clean --startup
  printf '%s\n' '#!/bin/bash' 'cat >/dev/null' "printf 'echo unwanted\\0'" >.local/bin/fzf
  printf '%s\n' '#!/bin/bash' 'cat >/dev/null' >.local/bin/pbcopy
  chmod +x .local/bin/{fzf,pbcopy}
  bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log <<'INPUT'
echo keep
my hc
my history command list keep
my hc rm unwanted <<<y
 my hc list private
history
 history -w after
INPUT
  diff -u <(printf '%s\n' 'echo keep' 'my hc' 'my history command list keep' 'my hc rm unwanted <<<y') <(saved_commands)
  diff -u "$HISTFILE" after
}

@test "cd without an argument picks and lists a recent directory" {
  profile_history
  mkdir 'work dir' .config/my
  touch 'work dir/selected'
  echo "$HOME/work dir" >.config/my/dirs
  printf '%s\n' '#!/bin/bash' echo cat >.local/bin/fzf
  chmod +x .local/bin/fzf
  run -0 --separate-stderr bash --rcfile "$HOME/.config/shell/profile" -ic 'cd >listing && pwd'
  grep -Fx selected listing
  [[ ${lines[-1]} == "$HOME/work dir" ]]
}
