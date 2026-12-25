#!/usr/bin/env bats

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/shared history"
  mkdir -p "$HOME/.config" "$HOME/.local/bin"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../home/.config/shell" && pwd)" "$HOME/.config/shell"
  cd -- "$HOME" || return
  echo "echo unwanted" >"$HISTFILE"
  # Stand in for the picker. Another pane can write while we choose.
  cat >"$HOME/.local/bin/fzf" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >args
cat >candidates
[[ ! -e append ]] || cat append >>"$HISTFILE"
[[ ! -e replace ]] || cp replace "$HISTFILE"
[[ -e selection ]] || exit 130
cat selection
SH
  chmod +x "$HOME/.local/bin/fzf"
}

@test "my history edit refreshes the next prompt and records typed and Tab-completed commands" {
  # Tab adds a trailing space after edit. Use a real prompt between commands to run the history hook.
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    ' edit() { grep -Fxv "echo unwanted" "$1" >saved && mv saved "$1"; }' \
    ' EDITOR=edit' \
    'my history edit' \
    'my history edit ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my history edit' 'my history edit ') "$HISTFILE"
  diff -u "$HISTFILE" after
}

invoke_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    fail_edit() { return 42; }
    EDITOR=fail_edit
    copy() { cat >clipboard; }
    my "$@"' \
    "$HOME/.config/shell/profile" "$@"
}

@test "my rejects incomplete, unknown and extra arguments before opening the editor" {
  run -2 invoke_my
  [[ $output == "Usage: my history "* ]]
  run -2 invoke_my history
  run -2 invoke_my other edit
  run -2 invoke_my history other
  run -2 invoke_my history edit extra
  run -2 invoke_my history clean extra
}

@test "my history edit reports a disabled history file and propagates editor failure" {
  HISTFILE='' run -1 invoke_my history edit
  [[ $output == *HISTFILE* ]]
  run -42 invoke_my history edit
  [[ -z $output ]]
}

@test "list prints distinct commands newest first and matches literal text including spaces" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  run -0 invoke_my history list
  [[ $output == $'git show a.b\ngit show axb\nls' ]]
  run -0 invoke_my history list show a.b
  [[ $output == 'git show a.b' ]]
  run -0 invoke_my history list missing
  [[ -z $output && ! -e candidates ]]
}

@test "Bash trims on startup and clean handles its own Tab-completed invocation" {
  printf '%s\n' 'echo one' 'echo two' 'echo one ' 'my history clean' 'echo three' >"$HISTFILE"
  # shellcheck disable=SC2016
  printf '%s\n' \
    ' history -w "$HOME/start"' \
    'echo two' \
    'my history clean ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo two' 'echo one' 'my history clean' 'echo three') start
  diff -u <(printf '%s\n' 'echo one' 'echo three' 'echo two' 'my history clean') "$HISTFILE"
  diff -u "$HISTFILE" after
}

@test "clean trims trailing spaces and tabs before keeping the newest occurrence" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' '' 'ls ' $'ls\t ' 'git show a.b ' >"$HISTFILE"
  run -0 invoke_my history clean
  [[ $output == *"3 duplicate"* ]]
  diff -u <(printf '%s\n' 'git show axb' '' 'ls' 'git show a.b') "$HISTFILE"
  ln "$HISTFILE" original
  run -0 invoke_my history clean
  [[ $output == *"0 duplicate"* && $HISTFILE -ef original ]]
}

@test "clean trims unique entries without changing leading or internal whitespace or adding a newline" {
  printf ' echo  one \t\n\tgit\tstatus\t ' >"$HISTFILE"
  run -0 invoke_my history clean
  [[ $output == *"0 duplicate"* && $output == *"Trimmed"* ]]
  cmp <(printf ' echo  one\n\tgit\tstatus') "$HISTFILE"
}

@test "clean preserves an escaped space as part of the argument" {
  printf '%s\n' 'echo a\   ' 'echo b\\  ' 'echo a' >"$HISTFILE"
  run -0 invoke_my history clean
  diff -u <(printf '%s\n' 'echo a\ ' "echo b\\\\" 'echo a') "$HISTFILE"
}

@test "clean keeps the latest timestamp and trims only the end of a multiline command" {
  printf '%s\n' '#1740000001' 'echo one ' 'echo two' '#1740000002' 'echo two' \
    '#1740000003' 'echo one ' $'echo two \t' >"$HISTFILE"
  run -0 invoke_my history clean
  diff -u <(printf '%s\n' '#1740000002' 'echo two' '#1740000003' 'echo one ' 'echo two') "$HISTFILE"
}

@test "list text --delete previews the literal matches and confirms the count including repeats" {
  printf '%s\n' 'git show a.b' 'git show axb' 'git show a.b extra' 'git show a.b' >"$HISTFILE"
  run -0 --separate-stderr invoke_my history list show a.b --delete <<<y
  [[ $output == $'git show a.b\ngit show a.b extra' ]]
  [[ $stderr == *"3 matching history entries"* ]]
  diff -u <(echo 'git show axb') "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "list --delete requires search text and leaves the file alone on no match or no confirmation" {
  run -2 invoke_my history list --delete <<<y
  run -2 invoke_my history list '   ' --delete <<<y
  run -0 invoke_my history list missing --delete <<<y
  [[ $output != *'[y/N]'* ]]
  run -0 invoke_my history list unwanted --delete <<<n
  run -0 invoke_my history list unwanted --delete </dev/null
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "list after -- searches for a literal --delete without prompting" {
  echo 'git branch --delete' >>"$HISTFILE"
  run -0 invoke_my history list -- --delete <<<y
  [[ $output == 'git branch --delete' ]]
  grep -Fxq 'git branch --delete' "$HISTFILE"
}

@test "copy passes the query to fzf and copies a literal command without executing it or adding a newline" {
  # shellcheck disable=SC2016
  local cmd='echo $(touch ran) 日本語'
  printf '%s\n' "$cmd" 'ls' "$cmd" >"$HISTFILE"
  printf '%s\0' "$cmd" >selection
  run -0 invoke_my history copy echo 日本語
  grep -Fxq 'echo 日本語' args
  cmp <(printf '%s\0%s' "$cmd" ls) candidates
  cmp <(printf %s "$cmd") clipboard
  [[ ! -e ran ]]
}

@test "delete removes all exact matches for the marked commands and keeps new appends" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  printf '%s\0' 'ls' 'git show a.b' >selection
  printf '%s\n' 'echo concurrent' 'ls' >append
  run -0 invoke_my history delete git <<<y
  [[ $output == *"3 matching history entries"* ]]
  grep -Fxq -- --multi args
  grep -Fxq git args
  diff -u <(printf '%s\n' 'git show axb' 'echo concurrent' ls) "$HISTFILE"
}

@test "delete keeps timestamped multiline records together and preserves a history symlink" {
  mv "$HISTFILE" original
  ln -s "$PWD/original" "$HISTFILE"
  printf '%s\n' '#1740000001' 'echo one' 'echo two' '#1740000002' 'echo two' >original
  printf 'echo one\necho two\0' >selection
  run -0 invoke_my history delete <<<Y
  cmp <(printf 'echo two\0echo one\necho two') candidates
  [[ -L $HISTFILE ]]
  diff -u <(printf '%s\n' '#1740000002' 'echo two') original
}

@test "Esc, declining deletion and EOF leave the clipboard and history alone" {
  echo untouched >clipboard
  run -130 invoke_my history copy
  run -130 invoke_my history delete <<<y
  printf 'echo unwanted\0' >selection
  run -0 invoke_my history delete <<<n
  run -0 invoke_my history delete </dev/null
  diff -u <(echo 'echo unwanted') "$HISTFILE"
  diff -u <(echo untouched) clipboard
}

@test "delete refuses to overwrite an edit made in another pane" {
  echo 'echo other' >replace
  printf 'echo unwanted\0' >selection
  run -1 invoke_my history delete <<<y
  [[ $output == *"History changed"* ]]
  cmp replace "$HISTFILE"
}

@test "delete and clean leave mixed timestamp formats alone when command boundaries are ambiguous" {
  printf '%s\n' 'ls' '#1740000001' 'echo one' 'echo two' >"$HISTFILE"
  cp "$HISTFILE" original
  run -1 invoke_my history delete <<<y
  [[ $output == *"my history edit"* ]]
  run -1 invoke_my history list one --delete <<<y
  [[ $output == *"my history edit"* ]]
  run -1 invoke_my history clean
  [[ $output == *"my history edit"* ]]
  cmp original "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "Bash records my history commands and their queries after deleting a saved entry" {
  printf 'echo unwanted\0' >selection
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    'my history' \
    'my history list keep' \
    'my history delete unwanted <<<y' \
    ' my history list private' \
    'history' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my history' 'my history list keep' 'my history delete unwanted <<<y') "$HISTFILE"
  diff -u "$HISTFILE" after
}
