#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/shared history"
  export PATH="$HOME/.local/bin:$PATH"
  mkdir -p "$HOME/.config/shell" "$HOME/.local/bin"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  cd -- "$HOME" || return
  echo "echo unwanted" >"$HISTFILE"
  cat >"$HOME/.local/bin/fzf" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >args
cat >candidates
[[ ! -e append ]] || cat append >>"$HISTFILE"
[[ ! -e replace ]] || cp replace "$HISTFILE"
[[ -e selection ]] || exit 130
cat selection
SH
  printf '%s\n' '#!/bin/bash' 'cat >clipboard' >.local/bin/pbcopy
  chmod +x .local/bin/{fzf,pbcopy}
}

@test "the linked profile loads my, registers completion and finds history after changing directories" {
  export HOMEBREW_PREFIX="$HOME/empty"
  # shellcheck disable=SC2016
  run -0 --separate-stderr /bin/bash --rcfile "$HOME/.config/shell/profile" -ic '
    complete -p my && builtin cd / && my ch list unwanted'
  [[ $output == *"complete -F __complete_my my"* ]]
  [[ ${lines[-1]} == 'echo unwanted' ]]
}

@test "my command_history edit refreshes the next prompt and records typed and Tab-completed commands" {
  cat >.local/bin/edit <<'SH'
#!/bin/bash
grep -Fxv "echo unwanted" "$1" >saved && mv saved "$1"
SH
  chmod +x .local/bin/edit
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    ' EDITOR=edit' \
    'my ch edit' \
    'my command_history edit ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my ch edit' 'my command_history edit ') "$HISTFILE"
  diff -u "$HISTFILE" after
}

invoke_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"; EDITOR=false my "$@"' "$HOME/.config/shell/profile" "$@"
}

terminal_list() {
  # shellcheck disable=SC2016
  python3 -c '
import os, subprocess, sys, tty
reader, writer = os.openpty()
tty.setraw(writer)
subprocess.run(sys.argv[1:], stdout=writer, check=True)
os.set_blocking(reader, False)
sys.stdout.buffer.write(os.read(reader, 4096))
' bash -c 'source "$HOME/.config/shell/profile"; my ch list "$@"' bash "$@"
}

@test "my prints the help on standard output with help, --help or no action" {
  local args
  run -0 --separate-stderr invoke_my
  [[ $output == *$'\n  command_history '* && -z $stderr ]]
  for args in help --help; do
    run -0 --separate-stderr invoke_my "$args"
    [[ $output == *$'\n  command_history '* && -z $stderr ]]
  done
  for args in ch command_history 'ch --help' 'help ch'; do
    # shellcheck disable=SC2086
    run -0 --separate-stderr invoke_my $args
    [[ $output == *$'\n  list '* && -z $stderr ]]
  done
}

@test "my rejects unknown and extra arguments before opening the editor and names the mistake" {
  run -2 --separate-stderr invoke_my ch list git --oneline
  [[ -z $output && $stderr == "Error: unknown flag: --oneline"*Usage:* ]]
  run -2 invoke_my history list
  run -2 invoke_my other edit
  run -2 invoke_my ch other
  run -2 invoke_my ch edit extra
  run -2 invoke_my ch clean extra
}

@test "my ch edit reports a disabled history file and propagates editor failure" {
  HISTFILE='' run -1 invoke_my ch edit
  [[ $output == *HISTFILE* ]]
  printf '%s\n' '#!/bin/bash' 'exit 42' >"failed editor"
  chmod +x "failed editor"
  EDITOR="$HOME/failed editor" run -42 "$my" ch edit
  [[ -z $output ]]
}

@test "list prints distinct commands newest first and matches literal text including spaces" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  run -0 invoke_my ch list
  [[ $output == $'git show a.b\ngit show axb\nls' ]]
  run -0 invoke_my command_history list show a.b
  [[ $output == 'git show a.b' ]]
  run -0 invoke_my ch list missing
  [[ -z $output && ! -e candidates ]]
}

@test "list ignores case for every term and quoted phrase while preserving original spelling" {
  printf '%s\n' 'git log --oneline main' 'git log dev' 'git show main' \
    'git -C repo log main' 'Git log main' >"$HISTFILE"
  run -0 invoke_my ch list MAIN git LoG
  [[ $output == $'Git log main\ngit -C repo log main\ngit log --oneline main' ]]
  run -0 invoke_my command_history list 'GIT LOG' main
  [[ $output == $'Git log main\ngit log --oneline main' ]]
}

@test "list folds Unicode for matching and preserves case variants and non-UTF-8 bytes" {
  printf 'echo Straße\necho STRASSE\necho Straße\necho \377\n' >"$HISTFILE"
  run -0 invoke_my ch list strasse
  [[ $output == $'echo Straße\necho STRASSE' ]]
  invoke_my ch list ECHO >matches
  cmp <(printf 'echo \377\necho Straße\necho STRASSE\n') matches
}

@test "list matches both spellings of ガ and previews and deletes only the voiced entries" {
  local decomposed=$'カ\xe3\x82\x99'
  printf '%s\n' 'echo カ' "echo $decomposed" 'echo ガ' >"$HISTFILE"
  run -0 invoke_my ch list ガ
  [[ $output == "echo ガ"$'\n'"echo $decomposed" ]]
  run -0 --separate-stderr invoke_my ch list "$decomposed" --delete <<<y
  [[ $output == "echo ガ"$'\n'"echo $decomposed" ]]
  [[ $stderr == *"Delete 2 matching history entries?"* ]]
  cmp <(echo 'echo カ') "$HISTFILE"
}

@test "list highlights every literal match and quoted phrase only on a color terminal" {
  export TERM=xterm-256color NO_COLOR=''
  echo 'Git Log a.b axb A.B' >"$HISTFILE"
  run -0 terminal_list a.b 'git log'
  [[ $output == $'\e[1;33mGit Log\e[0m \e[1;33ma.b\e[0m axb \e[1;33mA.B\e[0m' ]]
  run -0 invoke_my ch list a.b 'git log'
  [[ $output == 'Git Log a.b axb A.B' ]]
  run -0 terminal_list
  [[ $output == 'Git Log a.b axb A.B' ]]
  NO_COLOR=1 run -0 terminal_list Git
  [[ $output == 'Git Log a.b axb A.B' ]]
  TERM=dumb run -0 terminal_list Git
  [[ $output == 'Git Log a.b axb A.B' ]]
}

@test "highlighting covers overlapping hits and follows the original Unicode spelling" {
  export TERM=xterm-256color NO_COLOR=''
  printf 'Straße banana Straße!\377\n' >"$HISTFILE"
  terminal_list strasse ana >actual
  cmp <(printf '\033[1;33mStraße\033[0m b\033[1;33manana\033[0m \033[1;33mStraße\033[0m!\377\n') actual
}

@test "the highlighted delete preview uses the original commands for deletion" {
  export TERM=xterm-256color NO_COLOR=''
  printf '%s\n' 'echo Keep' 'echo Drop' 'echo Drop' >"$HISTFILE"
  run -0 --separate-stderr terminal_list drop --delete <<<y
  [[ $output == $'echo \e[1;33mDrop\e[0m' ]]
  [[ $stderr == *"2 matching history entries"* ]]
  diff -u <(echo 'echo Keep') "$HISTFILE"
}

@test "Bash trims on startup and clean handles its own Tab-completed invocation" {
  printf '%s\n' 'echo one' 'echo two' 'echo one ' 'my ch clean' 'echo three' >"$HISTFILE"
  # shellcheck disable=SC2016
  printf '%s\n' \
    ' history -w "$HOME/start"' \
    'echo two' \
    'my ch clean ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo two' 'echo one' 'my ch clean' 'echo three') start
  diff -u <(printf '%s\n' 'echo one' 'echo three' 'echo two' 'my ch clean') "$HISTFILE"
  diff -u "$HISTFILE" after
}

@test "clean trims trailing spaces and tabs before keeping the newest occurrence" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' '' 'ls ' $'ls\t ' 'git show a.b ' >"$HISTFILE"
  run -0 invoke_my ch clean
  [[ $output == *"3 duplicate"* ]]
  diff -u <(printf '%s\n' 'git show axb' '' 'ls' 'git show a.b') "$HISTFILE"
  ln "$HISTFILE" original
  run -0 invoke_my ch clean
  [[ $output == *"0 duplicate"* && $HISTFILE -ef original ]]
}

@test "clean trims unique entries without changing leading or internal whitespace or adding a newline" {
  printf ' echo  one \t\n\tgit\tstatus\t ' >"$HISTFILE"
  run -0 invoke_my ch clean
  [[ $output == *"0 duplicate"* && $output == *"Trimmed"* ]]
  cmp <(printf ' echo  one\n\tgit\tstatus') "$HISTFILE"
}

@test "clean preserves an escaped space as part of the argument" {
  printf '%s\n' 'echo a\   ' 'echo b\\  ' 'echo a' >"$HISTFILE"
  run -0 invoke_my ch clean
  diff -u <(printf '%s\n' 'echo a\ ' "echo b\\\\" 'echo a') "$HISTFILE"
}

@test "clean keeps the latest timestamp and trims only the end of a multiline command" {
  printf '%s\n' '#1740000001' 'echo one ' 'echo two' '#1740000002' 'echo two' \
    '#1740000003' 'echo one ' $'echo two \t' >"$HISTFILE"
  run -0 invoke_my ch clean
  diff -u <(printf '%s\n' '#1740000002' 'echo two' '#1740000003' 'echo one ' 'echo two') "$HISTFILE"
}

@test "list --delete previews and removes only all-term matches, counting repeats" {
  printf '%s\n' 'git show a.b' 'git show axb' 'git log a.b' 'Git Show --stat A.B' 'git show a.b' >"$HISTFILE"
  run -0 --separate-stderr invoke_my ch list a.b SHOW --delete <<<y
  [[ $output == $'git show a.b\nGit Show --stat A.B' ]]
  [[ $stderr == *"3 matching history entries"* ]]
  diff -u <(printf '%s\n' 'git show axb' 'git log a.b') "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "list --delete works before, between and after the terms" {
  local args
  for args in '--delete git log' 'git --delete log' 'git log --delete'; do
    printf '%s\n' 'git log' ls >"$HISTFILE"
    # shellcheck disable=SC2086
    run -0 invoke_my ch list $args <<<y
    [[ $(cat "$HISTFILE") == ls ]]
  done
}

@test "list --delete requires search text and leaves the file alone on no match or no confirmation" {
  run -2 invoke_my ch list --delete <<<y
  [[ $output == "Error: --delete needs a search term"* ]]
  run -2 invoke_my ch list '   ' --delete <<<y
  run -0 invoke_my ch list missing --delete <<<y
  [[ $output != *'[y/N]'* ]]
  run -0 invoke_my ch list unwanted --delete <<<n
  run -0 invoke_my ch list unwanted --delete </dev/null
  run -0 invoke_my ch list unwanted --delete < <(printf y)
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "list after -- searches for a literal --delete without prompting" {
  echo 'git branch --delete' >>"$HISTFILE"
  local args
  for args in '-- git --delete' 'git -- --delete'; do
    # shellcheck disable=SC2086
    run -0 invoke_my ch list $args <<<y
    [[ $output == 'git branch --delete' ]]
  done
  grep -Fxq 'git branch --delete' "$HISTFILE"
}

@test "delete stops when it cannot print the preview or confirmation" {
  run -1 bash -c 'source "$HOME/.config/shell/profile"; my ch list unwanted --delete 1</dev/null' <<<y
  [[ $output != *'[y/N]'* ]]
  run -1 bash -c 'source "$HOME/.config/shell/profile"; my ch list unwanted --delete 2</dev/null' <<<y
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "an incomplete UTF-8 search term cannot delete part of a Unicode match" {
  echo 'echo 日本語' >"$HISTFILE"
  run -2 invoke_my ch list $'\x97' --delete <<<y
  diff -u <(echo 'echo 日本語') "$HISTFILE"
}

@test "copy preserves a multiline command with a trailing newline" {
  printf '#1740000001\nfirst\nsecond\n\n' >"$HISTFILE"
  printf 'first\nsecond\n\0' >selection
  run -0 "$my" ch copy
  cmp <(printf 'first\nsecond\n') clipboard
}

@test "child processes cannot change the calling directory through the shell descriptor" {
  mkdir extra
  cat >"$HOME/.local/bin/fzf" <<'SH'
#!/bin/bash
cat >/dev/null
printf 'extra\ncd' 2>/dev/null >&3 || :
printf 'echo unwanted\0'
SH
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my ch copy && [[ $PWD == "$HOME" ]]'
  cmp <(printf 'echo unwanted') clipboard
}

@test "concurrent prompt updates preserve both visits and keep a history symlink" {
  touch visits
  ln -s "$HOME/visits" .mydirs
  local path pid
  local -a pids=()
  for path in first second first; do
    "$my" --record "$path" &
    pids+=("$!")
  done
  for pid in "${pids[@]}"; do wait "$pid"; done
  [[ -L .mydirs ]]
  diff -u <(printf '%s\n' "$HOME/first" "$HOME/second") <(sort visits)
}

@test "copy passes the query to fzf and copies a literal command without executing it or adding a newline" {
  # shellcheck disable=SC2016
  local cmd='echo $(touch ran) 日本語'
  printf '%s\n' "$cmd" 'ls' "$cmd" >"$HISTFILE"
  printf '%s\0' "$cmd" >selection
  run -0 invoke_my command_history copy echo 日本語
  grep -Fxq 'echo 日本語' args
  cmp <(printf '%s\0%s' "$cmd" ls) candidates
  cmp <(printf %s "$cmd") clipboard
  [[ ! -e ran ]]
}

@test "delete removes all exact matches for the marked commands and keeps new appends" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  printf '%s\0' 'ls' 'git show a.b' >selection
  printf '%s\n' 'echo concurrent' 'ls' >append
  run -0 invoke_my ch delete git <<<y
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
  run -0 invoke_my ch delete <<<Y
  cmp <(printf 'echo two\0echo one\necho two') candidates
  [[ -L $HISTFILE ]]
  diff -u <(printf '%s\n' '#1740000002' 'echo two') original
}

@test "Esc, declining deletion and EOF leave the clipboard and history alone" {
  echo untouched >clipboard
  run -130 invoke_my command_history copy
  run -130 invoke_my ch delete <<<y
  printf 'echo unwanted\0' >selection
  run -0 invoke_my ch delete <<<n
  run -0 invoke_my ch delete </dev/null
  diff -u <(echo 'echo unwanted') "$HISTFILE"
  diff -u <(echo untouched) clipboard
}

@test "delete refuses to overwrite an edit made in another pane" {
  echo 'echo other' >replace
  printf 'echo unwanted\0' >selection
  run -1 invoke_my ch delete <<<y
  [[ $output == *"History changed"* ]]
  cmp replace "$HISTFILE"
}

@test "delete and clean leave mixed timestamp formats alone when command boundaries are ambiguous" {
  printf '%s\n' 'ls' '#1740000001' 'echo one' 'echo two' >"$HISTFILE"
  cp "$HISTFILE" original
  run -1 invoke_my ch delete <<<y
  [[ $output == *"my ch edit"* ]]
  run -1 invoke_my ch list one --delete <<<y
  [[ $output == *"my ch edit"* ]]
  run -1 invoke_my ch clean
  [[ $output == *"my ch edit"* ]]
  cmp original "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "Bash records both command history spellings and their queries after deleting a saved entry" {
  printf 'echo unwanted\0' >selection
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    'my ch' \
    'my command_history list keep' \
    'my ch delete unwanted <<<y' \
    ' my ch list private' \
    'history' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my ch' 'my command_history list keep' 'my ch delete unwanted <<<y') "$HISTFILE"
  diff -u "$HISTFILE" after
}

@test "my dh lists newest first and deletes only confirmed directory matches" {
  printf '%s\n' '/My Repo/src' '/other' '/My Repo/src' >.mydirs
  HISTFILE='' run -0 invoke_my directory_history list
  [[ $output == $'/My Repo/src\n/other' ]]
  run -0 invoke_my dh list SRC 'my repo' --delete <<<n
  [[ $output == *"Delete 2 matching history entries?"* ]]
  run -0 invoke_my dh list SRC 'my repo' --delete <<<y
  [[ $(cat .mydirs) == /other ]]
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
  run -2 invoke_my dh list --delete
  [[ $output == *"my directory_history list "* ]]
}

@test "my dh copy and delete use the directory picker and preserve spaces" {
  printf '%s\n' '/work dir ' '/other' >.mydirs
  printf '/work dir \0' >selection
  run -0 invoke_my dh copy work
  diff -u <(printf '/work dir ') clipboard
  cmp <(printf '/work dir \0/other') candidates
  run -0 invoke_my directory_history delete <<<y
  [[ $(cat .mydirs) == /other ]]
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my dh cd and cd without an argument pick from the other existing visits on the whole screen" {
  mkdir 'work dir'
  ln -s . here
  printf '%s\n' "$HOME" "$HOME/here" "$HOME/work dir" /gone >.mydirs
  run -130 invoke_my dh cd
  [[ $(cat candidates) == "$HOME/work dir" ]]
  diff -u <(printf '%s\n' --prompt 'Directory > ' --query '' \
    --scheme=path --tiebreak=pathname,index --keep-right --filepath-word --height 100%) args
  echo "$HOME/work dir" >selection
  run -0 --separate-stderr bash --rcfile "$HOME/.config/shell/profile" -ic 'cd >/dev/null && pwd'
  [[ ${lines[-1]} == "$HOME/work dir" ]]
}

@test "changing directory keeps a visit to an unplugged disk" {
  mkdir -p disk/work other
  printf '%s\n' "$HOME/disk/work" "$HOME/other" >.mydirs
  mv disk unplugged
  # shellcheck disable=SC2016
  bash -c 'source "$HOME/.config/shell/profile"; cdls other'
  grep -Fx "$HOME/disk/work" .mydirs
  run -130 invoke_my dh cd
  [[ $(cat candidates) == "$HOME/other" ]]
  mv unplugged disk
  run -130 invoke_my dh cd
  diff -u .mydirs candidates
}

@test "my dh edit targets the directory file and clean keeps the newest existing paths" {
  mkdir 'work ' other
  printf '%s\n' "$HOME/work " "$HOME/gone" "$HOME/other" "$HOME/work " | EDITOR="tee" "$my" dh edit >/dev/null
  run -0 invoke_my directory_history clean
  diff -u <(printf '%s\n' "$HOME/work " "$HOME/other") .mydirs
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my fh searches, copies and forgets paths without deleting files or changing other histories" {
  touch 'My Notes '
  echo /keep >.mydirs
  printf '%s\n' "$HOME/My Notes " /other "$HOME/My Notes " >.recent_files
  HISTFILE='' run -0 invoke_my file_history list
  [[ $output == "$HOME/My Notes "$'\n/other' ]]
  printf '%s\0' "$HOME/My Notes " >selection
  run -0 invoke_my fh copy notes
  cmp <(printf '%s' "$HOME/My Notes ") clipboard
  run -0 invoke_my fh delete <<<n
  [[ $output == *"Delete 2 matching history entries?"* ]]
  run -0 invoke_my fh list NOTES my --delete <<<y
  [[ $output == *"Delete 2 matching history entries?"* ]]
  [[ -f 'My Notes ' && $(cat .recent_files) == /other ]]
  [[ $(cat .mydirs) == /keep && $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my fh edit opens the file list and clean preserves distinct regular files in order" {
  touch 'first ' second
  printf '%s\n' "$HOME/first " "$HOME" "$HOME/gone" "$HOME/second" "$HOME/first " | EDITOR="tee" "$my" fh edit >/dev/null
  run -0 invoke_my file_history clean
  diff -u <(printf '%s\n' "$HOME/first " "$HOME/second") .recent_files
}

@test "my fh open filters stale paths, forwards the query and promotes the selected file" {
  touch first 'my notes'
  printf '%s\n' "$HOME/first" "$HOME/gone" "$HOME/my notes" >.recent_files
  run -2 invoke_my ch open
  run -2 invoke_my dh open
  run -130 invoke_my fh open
  printf '%s\n' "$HOME/my notes" >selection
  cat >.local/bin/record <<'SH'
#!/bin/bash
printf '%s\n' "$@" >opened
SH
  chmod +x .local/bin/record
  EDITOR=record "$my" file_history open my notes
  diff -u <(printf '%s\n' --prompt 'File > ' --query 'my notes' \
    --scheme=path --tiebreak=pathname,index --keep-right --filepath-word) args
  diff -u <(printf '%s\n' "$HOME/first" "$HOME/my notes") candidates
  cmp selection opened
  diff -u <(printf '%s\n' "$HOME/my notes" "$HOME/first" "$HOME/gone") .recent_files
}

@test "my rh keeps nested repositories and skips visits inside linked worktrees" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local root
  root=$(pwd -P)
  git init -q 'App Repo'
  git -C 'App Repo' -c user.name=test -c user.email=test@example.org commit -qm initial --allow-empty
  git -C 'App Repo' worktree add -q --detach "$root/linked"
  git init -q --separate-git-dir="$root/nested.git" 'App Repo/nested'
  mkdir 'App Repo/src' 'App Repo/tests' linked/docs ordinary
  printf '%s\n' "$root/ordinary" "$root/App Repo/src" "$root/linked/docs" "$root/gone" \
    "$root/App Repo/nested" "$root/App Repo/tests" >.mydirs
  run -0 invoke_my rh
  diff -u <(printf '%s\n' "$root/App Repo" "$root/App Repo/nested") <(printf '%s\n' "$output")
  run -0 invoke_my repository_history list APP nested
  [[ $output == "$root/App Repo/nested" ]]
  run -0 invoke_my dh list --repo src
  [[ -z $output ]]
  run -0 invoke_my directory_history list --repo linked
  [[ -z $output ]]
}

@test "a linked worktree visit stays in my dh and my go without adding a repository to my rh" {
  branch_repo
  local linked
  linked="$(pwd -P)/.worktrees/topic"
  git worktree add -qb topic "$linked"
  echo "$linked" >.mydirs
  run -0 invoke_my rh list
  [[ -z $output ]]
  run -1 invoke_my rh cd
  [[ $output == 'History is empty.' ]]
  run -1 invoke_my rh copy
  [[ $output == 'History is empty.' ]]
  run -0 invoke_my dh list
  [[ $output == "$linked" ]]
  run -130 invoke_my go
  tr '\0' '\n' <candidates | grep -Fxq "[repo] $linked"
}

@test "repository history rejects mutations and preserves literal directory searches" {
  echo /work/--repo >.mydirs
  for action in delete clean edit open; do
    run -2 invoke_my rh "$action"
  done
  run -2 invoke_my rh list work --delete <<<y
  run -2 invoke_my dh list --repo work --delete <<<y
  run -0 invoke_my dh list -- --repo
  [[ $output == /work/--repo ]]
  [[ $(cat .mydirs) == /work/--repo ]]
}

@test "my rh picks roots for copy and cd in the calling shell" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local repo
  repo="$(pwd -P)/my repo"
  git init -q "$repo"
  mkdir "$repo/src"
  echo "$repo/src" >.mydirs
  run -130 invoke_my rh cd
  printf '%s\0' "$repo" >selection
  run -0 invoke_my repository_history copy my repo
  cmp <(printf %s "$repo") clipboard
  cmp clipboard candidates
  grep -Fxq 'my repo' args
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my rh cd repo >/dev/null && pwd -P'
  [[ $output == "$repo" ]]
  cd "$repo/src" || return
  run -130 invoke_my rh cd
  [[ $(cat candidates) == "$repo" ]]
  cd "$repo" || return
  run -1 invoke_my rh cd
  [[ $output == 'History is empty.' ]]
}

branch_repo() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  git init -q -b main
  git config user.name test
  git config user.email test@example.org
  GIT_COMMITTER_DATE='2024-01-01T00:00:00Z' git commit -qm initial --allow-empty
}

@test "my bh keeps the latest switch per local branch and skips detached, deleted and unused names" {
  branch_repo
  git branch unused
  git switch -qc feature/login
  git switch -qc gone
  git switch -qc fix/auth
  git switch -q --detach
  git switch -q feature/login
  git branch -d gone
  run -0 invoke_my bh
  [[ $output == $'* feature/login\nfix/auth\nmain' ]]
  run -0 invoke_my branch_history list AUTH
  [[ $output == fix/auth ]]
  git switch -q --detach
  run -0 invoke_my bh list
  [[ $output == $'feature/login\nfix/auth\nmain' ]]
}

@test "my bh list --all merges checkout times and keeps worktree order for ties" {
  branch_repo
  GIT_COMMITTER_DATE='2024-01-02T00:00:00Z' git worktree add -qb side 'side tree'
  GIT_COMMITTER_DATE='2024-01-03T00:00:00Z' git switch -qc local
  GIT_COMMITTER_DATE='2024-01-04T00:00:00Z' git -C 'side tree' switch -qc latest
  GIT_COMMITTER_DATE='2024-01-04T00:00:00Z' git worktree add -qb new 'new tree'
  git commit -qm later --allow-empty
  run -0 invoke_my bh list
  [[ $output == $'* local\nmain' ]]
  run -0 invoke_my bh list --all
  [[ $output == $'new\nlatest\n* local\nside\nmain' ]]
  printf 'latest\0' >selection
  run -0 invoke_my bh copy --all
  cmp <(printf latest) clipboard
}

@test "my bh list --all reports a failed reflog without printing partial history" {
  branch_repo
  git worktree add -qb side 'side tree'
  export real_git
  real_git=$(command -v git)
  cat >.local/bin/git <<'SH'
#!/bin/bash
if [[ $1 == -C && $2 == */'side tree' && $3 == reflog ]]; then exit 42; fi
exec "$real_git" "$@"
SH
  chmod +x .local/bin/git
  run -42 --separate-stderr invoke_my bh list --all
  [[ -z $output ]]
}

@test "my bh copy uses raw names and switch respects cancellation, Git changes and linked worktrees" {
  branch_repo
  git switch -qc topic
  git worktree add -qb linked 'side tree'
  printf 'topic\0' >selection
  run -0 invoke_my branch_history copy topic
  cmp <(printf topic) clipboard
  grep -Fxq topic args
  mv selection previous
  run -130 invoke_my bh switch
  [[ $(git branch --show-current) == topic ]]
  printf 'main\0' >selection
  run -0 invoke_my bh switch
  [[ $(git branch --show-current) == main ]]
  printf 'linked\0' >selection
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my bh switch linked >/dev/null && pwd -P'
  [[ $output == "$(pwd -P)/side tree" ]]
  [[ $(git branch --show-current) == main ]]
}

@test "my bh rejects mutation and reports Git errors without a traceback" {
  run -128 invoke_my bh list
  [[ $output != *Traceback* ]]
  branch_repo
  run -2 invoke_my bh list main --delete <<<y
  for action in edit delete clean cd open; do
    run -2 invoke_my bh "$action"
  done
  [[ $(git branch --show-current) == main ]]
}

go_destination() {
  # shellcheck disable=SC2016
  bash -c 'source "$HOME/.config/shell/profile"; my go >/dev/null && pwd -P'
}

@test "my go deduplicates roots, skips stale paths and navigates outside Git" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local root
  root="$(pwd -P)/my repo"
  git init -q "$root"
  mkdir "$root/src"
  printf '%s\n' "$root/src" "$root" "$root/gone" "$root/src" >.mydirs
  run -130 invoke_my go my repo
  grep -Fxq 'my repo' args
  cmp <(printf '[repo] %s\0[dir] %s/src' "$root" "$root") candidates
  printf '[repo] %s\0' "$root" >selection
  run -0 go_destination
  [[ $output == "$root" ]]
  printf '[dir] %s/src\0' "$root" >selection
  run -0 go_destination
  [[ $output == "$root/src" ]]
  cd "$root" || return
  run -130 invoke_my go
  cmp <(printf '[dir] %s/src' "$root") candidates
  cd src || return
  run -130 invoke_my go
  cmp <(printf '[repo] %s' "$root") candidates
}

@test "my go opens a recent file with spaces and rejects forged selections" {
  touch first 'my notes'
  printf '%s\n' "$HOME/first" "$HOME/gone" "$HOME/my notes" >.recent_files
  printf '[file] %s/gone\0' "$HOME" >selection
  run -1 invoke_my go
  [[ $output == 'Unexpected selection from fzf.' ]]
  printf '[file] %s/my notes\0' "$HOME" >selection
  EDITOR="echo" run -0 "$my" go
  [[ $output == "$HOME/my notes" ]]
  [[ $(head -1 .recent_files) == "$HOME/my notes" ]]
}

@test "my go omits the current branch, switches locally and enters linked worktrees" {
  branch_repo
  git switch -qc topic
  git worktree add -qb linked 'side tree'
  run -130 invoke_my go
  [[ $(git branch --show-current) == topic ]]
  [[ $(tr '\0' '\n' <candidates) != *'[branch] topic'* ]]
  printf '[branch] main\0' >selection
  run -0 invoke_my go
  [[ $(git branch --show-current) == main ]]
  printf '[branch] linked\0' >selection
  run -0 go_destination
  [[ $output == "$(pwd -P)/side tree" ]]
}

@test "clean leaves both histories intact when a path cannot be inspected" {
  ln -s loop loop
  printf '%s\n' "$HOME/gone" "$HOME/loop" "$HOME/loop" >original
  cp original .mydirs
  cp original .recent_files
  run -1 invoke_my dh clean
  [[ "$output" == *"$HOME/loop"* ]]
  run -1 invoke_my fh clean
  [[ "$output" == *"$HOME/loop"* ]]
  cmp original .mydirs
  cmp original .recent_files
}

@test "my ch pick prints the selected command without copying or running it" {
  printf '%s\n' 'touch ran' ls make 'echo hello' 'touch ran' >"$HISTFILE"
  printf 'touch ran\0' >selection
  run -0 invoke_my ch pick touch
  [[ $output == 'touch ran' && ! -e ran && ! -e clipboard ]]
  cmp <(printf 'touch ran\0echo hello') candidates
  grep -Fx 'History > ' args
  grep -Fx touch args
}

@test "Ctrl-R filters live Bash history and restores the selection at the end of the line" {
  printf 'echo 日本語\0' >selection
  bash -s <<'SH'
source "$HOME/.config/shell/profile"
history -c
for entry in 'echo 日本語' 'git status' ls make 'go run' 'echo 日本語'; do history -s "$entry"; done
READLINE_LINE='-a query' READLINE_POINT=2
__my_select_history || exit
[[ $READLINE_LINE == 'echo 日本語' && $READLINE_POINT == ${#READLINE_LINE} ]]
SH
  cmp <(printf 'echo 日本語\0go run\0git status') candidates
  grep -Fx -- '-a query' args
}

@test "cancelling Ctrl-R keeps the pending command and cursor" {
  bash -s <<'SH'
source "$HOME/.config/shell/profile"
history -s 'echo original'
READLINE_LINE='part done' READLINE_POINT=4
__my_select_history && exit 1
[[ $READLINE_LINE == 'part done' && $READLINE_POINT == 4 ]]
SH
  [[ -e candidates ]]
}
