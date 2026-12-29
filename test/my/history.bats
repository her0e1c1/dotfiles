#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/shared history"
  export PATH="$HOME/.local/bin:$PATH"
  mkdir -p "$HOME/.config/"{my,shell} "$HOME/.local/bin"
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
    complete -p my && builtin cd / && my hc list unwanted'
  [[ $output == *"complete -F __complete_my my"* ]]
  [[ ${lines[-1]} == 'echo unwanted' ]]
}

@test "my history command edit refreshes the next prompt and records typed and Tab-completed commands" {
  cat >.local/bin/edit <<'SH'
#!/bin/bash
grep -Fxv -e '#0' -e 'echo unwanted' "$1" >saved && mv saved "$1"
SH
  chmod +x .local/bin/edit
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    ' EDITOR=edit' \
    'my hc edit' \
    'my history command edit ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my hc edit' 'my history command edit ') <(saved_commands)
  diff -u "$HISTFILE" after
}

saved_commands() {
  grep -Evx '#[0-9]+' "${1:-$HISTFILE}"
}

invoke_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"; EDITOR=false my "$@"' "$HOME/.config/shell/profile" "$@"
}

terminal_hc() {
  # shellcheck disable=SC2016
  python3 -c '
import os, subprocess, sys, tty
reader, writer = os.openpty()
tty.setraw(writer)
subprocess.run(sys.argv[1:], stdout=writer, check=True)
os.set_blocking(reader, False)
sys.stdout.buffer.write(os.read(reader, 4096))
' bash -c 'source "$HOME/.config/shell/profile"; my hc "$@"' bash "$@"
}

@test "my prints the help on standard output with help, --help or no action" {
  local args
  run -0 --separate-stderr invoke_my
  [[ $output == *$'\n  history '* && -z $stderr ]]
  for args in help --help; do
    run -0 --separate-stderr invoke_my "$args"
    [[ $output == *$'\n  history '* && -z $stderr ]]
    [[ ! $output =~ $'\n  '(hc|hd|hf|hr|hb|[a-z]+_history)' ' ]]
  done
  for args in 'history command --help' 'hc --help' 'help hc'; do
    # shellcheck disable=SC2086
    run -0 --separate-stderr invoke_my $args
    [[ $output == *$'\n  list '* && -z $stderr ]]
  done
}

@test "my history --help lists each history type with its shortcut" {
  run -0 invoke_my history
  local help=$output
  run -0 --separate-stderr invoke_my history --help
  [[ $output == "$help" && -z $stderr ]]
  local kind shortcut
  while read -r kind shortcut; do
    grep -Eq "^  $kind +.*\\(my $shortcut\\)" <<<"$output"
  done <<'EOF'
command hc
directory hd
file hf
repository hr
branch hb
EOF
}

@test "the help of each history type shows its query, its default action and list" {
  local kind shortcut action name
  while read -r kind shortcut action; do
    for name in "$shortcut" "history $kind"; do
      # shellcheck disable=SC2086
      run -0 --separate-stderr invoke_my $name --help
      grep -Fq "  my $name [--] [query]" <<<"$output"
      grep -q "^Without an action, .*like $action\. List prints" <<<"$output"
    done
  done <<'EOF'
command hc copy
directory hd cd
file hf open
repository hr cd
branch hb cd
EOF
}

enter() {
  # shellcheck disable=SC2016
  bash -c 'source "$HOME/.config/shell/profile"; my "$@" >/dev/null && pwd -P' bash "$@"
}

@test "a command history without an action copies the picked command without running it" {
  printf '%s\n' 'touch ran' ls >"$HISTFILE"
  printf 'touch ran\0' >selection
  local name
  for name in hc 'history command' 'h command'; do
    rm -f clipboard
    # shellcheck disable=SC2086
    run -0 invoke_my $name
    [[ -z $output ]]
    cmp <(printf 'touch ran') clipboard
    cmp <(printf 'ls\0touch ran') candidates
    # shellcheck disable=SC2086
    run -0 invoke_my $name touch it
    grep -Fxq 'touch it' args
  done
  [[ ! -e ran ]]
}

@test "a directory history without an action changes the calling shell to the picked directory" {
  mkdir 'work dir'
  echo "$HOME/work dir" | tee selection >.config/my/dirs
  local name
  for name in hd 'history directory' 'h directory'; do
    # shellcheck disable=SC2086
    run -0 enter $name
    [[ $output == "$(pwd -P)/work dir" ]]
    # shellcheck disable=SC2086
    run -0 enter $name work dir
    [[ $output == "$(pwd -P)/work dir" ]]
    grep -Fxq 'work dir' args
  done
}

@test "a file history without an action opens the picked file" {
  touch 'my notes'
  echo "$HOME/my notes" | tee selection >.config/my/files
  printf '%s\n' '#!/bin/bash' 'printf "%s\n" "$@" >opened' >.local/bin/record
  chmod +x .local/bin/record
  local name
  for name in hf 'history file' 'h file'; do
    rm -f opened
    # shellcheck disable=SC2086
    EDITOR=record run -0 "$my" $name
    cmp selection opened
    rm opened
    # shellcheck disable=SC2086
    EDITOR=record run -0 "$my" $name my notes
    cmp selection opened
    grep -Fxq 'my notes' args
  done
}

@test "a repository history without an action changes the calling shell to the picked root" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local name repo
  repo="$(pwd -P)/my repo"
  git init -q "$repo"
  echo "$repo" >.config/my/dirs
  printf '%s\0' "$repo" >selection
  for name in hr 'history repository' 'h repository'; do
    # shellcheck disable=SC2086
    run -0 enter $name
    [[ $output == "$repo" ]]
    # shellcheck disable=SC2086
    run -0 enter $name my repo
    [[ $output == "$repo" ]]
    grep -Fxq 'my repo' args
  done
  [[ ! -e clipboard ]]
  cd "$repo" || return
  run -1 invoke_my hr
  [[ $output == 'History is empty.' ]]
}

@test "a branch history without an action switches to the picked branch or enters its worktree" {
  branch_repo
  git worktree add -qb linked 'side tree'
  git switch -qc topic
  local name
  for name in hb 'history branch' 'h branch'; do
    printf 'main\0' >selection
    # shellcheck disable=SC2086
    run -0 invoke_my $name
    [[ $(git branch --show-current) == main ]]
    printf 'topic\0' >selection
    # shellcheck disable=SC2086
    run -0 invoke_my $name to pic
    [[ $(git branch --show-current) == topic ]]
    grep -Fxq 'to pic' args
    printf 'linked\0' >selection
    # shellcheck disable=SC2086
    run -0 enter $name
    [[ $output == "$(pwd -P)/side tree" ]]
  done
  [[ $(git branch --show-current) == topic ]]
}

@test "cancelling the picker of a history type without an action changes nothing" {
  branch_repo
  git switch -qc topic
  git init -q repo
  touch notes
  echo "$(pwd -P)/repo" >.config/my/dirs
  echo "$HOME/notes" >.config/my/files
  mkdir before
  cp "$HISTFILE" before/commands
  cp .config/my/dirs before/directories
  cp .config/my/files before/files
  printf '%s\n' '#!/bin/bash' 'touch opened' >.local/bin/record
  chmod +x .local/bin/record
  local name
  for name in hc hd hf hr hb 'history command' 'history directory' 'history file' \
    'history repository' 'history branch'; do
    rm -f candidates
    # shellcheck disable=SC2016,SC2086
    run -0 bash -c 'source "$HOME/.config/shell/profile"
      EDITOR=record my "$@"
      [[ $? == 130 && $PWD == "$HOME" ]]' bash $name
    [[ -z $output && -s candidates ]]
  done
  [[ $(git branch --show-current) == topic && ! -e clipboard && ! -e opened ]]
  cmp before/commands "$HISTFILE"
  cmp before/directories .config/my/dirs
  cmp before/files .config/my/files
}

@test "a history type searches for words that are not actions, and for action names after --" {
  local word
  for word in delete other open; do
    run -130 invoke_my hc "$word"
    grep -Fxq "$word" args
  done
  run -130 invoke_my hc -- clean
  grep -Fxq clean args
  run -130 invoke_my hc -- purge
  grep -Fxq purge args
  run -130 invoke_my history command -- list
  grep -Fxq list args
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "my rejects the former history commands and shortcuts" {
  local name
  for name in command_history directory_history file_history repository_history branch_history ch dh fh rh bh; do
    run -2 invoke_my "$name" list
    [[ $output == *"unknown command \"$name\""* ]]
  done
}

@test "my rejects unknown and extra arguments before opening the editor and names the mistake" {
  run -2 --separate-stderr invoke_my hc list git --oneline
  [[ -z $output && $stderr == "Error: unknown flag: --oneline"*Usage:* ]]
  run -2 invoke_my history list
  run -2 invoke_my other edit
  run -2 invoke_my hc --delete unwanted
  run -2 invoke_my hc edit extra
  run -2 invoke_my hc clean extra
}

@test "my hc edit reports a disabled history file and propagates editor failure" {
  HISTFILE='' run -1 invoke_my hc edit
  [[ $output == *HISTFILE* ]]
  printf '%s\n' '#!/bin/bash' 'exit 42' >"failed editor"
  chmod +x "failed editor"
  EDITOR="$HOME/failed editor" run -42 "$my" hc edit
  [[ -z $output ]]
}

@test "list prints distinct commands newest first and matches literal text including spaces" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  run -0 invoke_my hc list
  [[ $output == $'git show a.b\ngit show axb\nls' ]]
  run -0 invoke_my history command list show a.b
  [[ $output == 'git show a.b' ]]
  run -0 invoke_my hc list missing
  [[ -z $output && ! -e candidates ]]
}

@test "list ignores case for every term and quoted phrase while preserving original spelling" {
  printf '%s\n' 'git log --oneline main' 'git log dev' 'git show main' \
    'git -C repo log main' 'Git log main' >"$HISTFILE"
  run -0 invoke_my hc list MAIN git LoG
  [[ $output == $'Git log main\ngit -C repo log main\ngit log --oneline main' ]]
  run -0 invoke_my history command list 'GIT LOG' main
  [[ $output == $'Git log main\ngit log --oneline main' ]]
}

@test "list folds Unicode for matching and preserves case variants and non-UTF-8 bytes" {
  printf 'echo Straße\necho STRASSE\necho Straße\necho \377\n' >"$HISTFILE"
  run -0 invoke_my hc list strasse
  [[ $output == $'echo Straße\necho STRASSE' ]]
  invoke_my hc list ECHO >matches
  cmp <(printf 'echo \377\necho Straße\necho STRASSE\n') matches
}

@test "list and rm --all match both spellings of ガ and skip the unvoiced entry" {
  local decomposed=$'カ\xe3\x82\x99'
  printf '%s\n' 'echo カ' "echo $decomposed" 'echo ガ' >"$HISTFILE"
  run -0 invoke_my hc list ガ
  [[ $output == "echo ガ"$'\n'"echo $decomposed" ]]
  run -0 --separate-stderr invoke_my hc rm --all "$decomposed" <<<y
  [[ $output == "echo ガ"$'\n'"echo $decomposed" ]]
  [[ $stderr == *"Delete 2 matching history entries?"* ]]
  cmp <(echo 'echo カ') "$HISTFILE"
}

@test "list highlights every literal match and quoted phrase only on a color terminal" {
  export TERM=xterm-256color NO_COLOR=''
  echo 'Git Log a.b axb A.B' >"$HISTFILE"
  run -0 terminal_hc list a.b 'git log'
  [[ $output == $'\e[1;33mGit Log\e[0m \e[1;33ma.b\e[0m axb \e[1;33mA.B\e[0m' ]]
  run -0 invoke_my hc list a.b 'git log'
  [[ $output == 'Git Log a.b axb A.B' ]]
  run -0 terminal_hc list
  [[ $output == 'Git Log a.b axb A.B' ]]
  NO_COLOR=1 run -0 terminal_hc list Git
  [[ $output == 'Git Log a.b axb A.B' ]]
  TERM=dumb run -0 terminal_hc list Git
  [[ $output == 'Git Log a.b axb A.B' ]]
}

@test "highlighting covers overlapping hits and follows the original Unicode spelling" {
  export TERM=xterm-256color NO_COLOR=''
  printf 'Straße banana Straße!\377\n' >"$HISTFILE"
  terminal_hc list strasse ana >actual
  cmp <(printf '\033[1;33mStraße\033[0m b\033[1;33manana\033[0m \033[1;33mStraße\033[0m!\377\n') actual
}

@test "the highlighted rm --all preview uses the original commands for deletion" {
  export TERM=xterm-256color NO_COLOR=''
  printf '%s\n' 'echo Keep' 'echo Drop' 'echo Drop' >"$HISTFILE"
  run -0 --separate-stderr terminal_hc rm --all drop <<<y
  [[ $output == $'echo \e[1;33mDrop\e[0m' ]]
  [[ $stderr == *"2 matching history entries"* ]]
  diff -u <(echo 'echo Keep') "$HISTFILE"
}

@test "Bash leaves a few duplicates on startup and clean records both Tab-completed invocations" {
  printf '#1\n%s\n' 'echo one' 'echo two' 'echo one ' 'my hc clean --startup' 'echo three' >"$HISTFILE"
  # shellcheck disable=SC2016
  printf '%s\n' \
    ' history -w "$HOME/start"' \
    'echo two' \
    'my hc clean --startup ' \
    ' history -w "$HOME/short"' \
    'echo one' \
    'my history command clean ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo one' 'echo two' 'echo one ' 'my hc clean --startup' 'echo three') <(saved_commands start)
  diff -u <(printf '%s\n' 'echo one' 'echo two' 'echo one ' 'my hc clean --startup' 'echo three' \
    'echo two' 'my hc clean --startup ') <(saved_commands short)
  diff -u <(printf '%s\n' 'echo three' 'echo two' 'my hc clean --startup' 'echo one' 'my history command clean') <(saved_commands)
  diff -u "$HISTFILE" after
}

@test "Bash appends the current command before clean with an explicit flag value or end of options" {
  printf '%s\n' 'my hc clean --startup=false ' ' history -w first' 'my h command clean -- ' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo unwanted' 'my hc clean --startup=false') <(saved_commands first)
  diff -u <(printf '%s\n' 'echo unwanted' 'my hc clean --startup=false' 'my h command clean --') <(saved_commands)
}

@test "Bash leaves pending history alone when clean is a query or has invalid arguments" {
  bash -s "$my" <<'SH'
eval "$("$1" init bash)"
history -s 'echo pending'
my hc -- clean
[[ $? == 130 ]] || exit 1
my hc clean extra
[[ $? == 2 ]]
SH
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "clean stops if Bash cannot append its pending history" {
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  run -42 bash -s "$my" <<'SH'
eval "$("$1" init bash)"
history() { return 42; }
my hc clean
SH
  diff -u <(printf '%s\n' 'echo one' 'echo one') "$HISTFILE"
}

@test "clean trims trailing spaces and tabs before keeping the newest occurrence" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' '' 'ls ' $'ls\t ' 'git show a.b ' >"$HISTFILE"
  run -0 invoke_my hc clean
  [[ $output == *"3 duplicate"* ]]
  diff -u <(printf '%s\n' 'git show axb' '' 'ls' 'git show a.b') "$HISTFILE"
  ln "$HISTFILE" original
  run -0 invoke_my hc clean
  [[ $output == *"0 duplicate"* && $HISTFILE -ef original ]]
}

@test "clean trims unique entries without changing leading or internal whitespace or adding a newline" {
  printf ' echo  one \t\n\tgit\tstatus\t ' >"$HISTFILE"
  run -0 invoke_my hc clean
  [[ $output == *"0 duplicate"* && $output == *"Trimmed"* ]]
  cmp <(printf ' echo  one\n\tgit\tstatus') "$HISTFILE"
}

@test "clean preserves an escaped space as part of the argument" {
  printf '%s\n' 'echo a\   ' 'echo b\\  ' 'echo a' >"$HISTFILE"
  run -0 invoke_my hc clean
  diff -u <(printf '%s\n' 'echo a\ ' "echo b\\\\" 'echo a') "$HISTFILE"
}

@test "clean keeps the latest timestamp and trims only the end of a multiline command" {
  printf '%s\n' '#1740000001' 'echo one ' 'echo two' '#1740000002' 'echo two' \
    '#1740000003' 'echo one ' $'echo two \t' >"$HISTFILE"
  run -0 invoke_my hc clean
  diff -u <(printf '%s\n' '#1740000002' 'echo two' '#1740000003' 'echo one ' 'echo two') "$HISTFILE"
}

@test "rm --all previews and removes without fzf only all-term matches, counting repeats" {
  printf '%s\n' 'git show a.b' 'git show axb' 'git log a.b' 'Git Show --stat A.B' 'git show a.b' >"$HISTFILE"
  run -0 --separate-stderr invoke_my hc rm --all a.b SHOW <<<y
  [[ $output == $'git show a.b\nGit Show --stat A.B' ]]
  [[ $stderr == *"3 matching history entries"* ]]
  diff -u <(printf '%s\n' 'git show axb' 'git log a.b') "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "rm --all works before, between and after the terms" {
  local args
  for args in '--all git log' 'git --all log' 'git log --all'; do
    printf '%s\n' 'git log' ls >"$HISTFILE"
    # shellcheck disable=SC2086
    run -0 invoke_my hc rm $args <<<y
    [[ $(cat "$HISTFILE") == ls ]]
  done
}

@test "rm --all requires search text and leaves the file alone on no match or no confirmation" {
  run -2 invoke_my hc rm --all <<<y
  [[ $output == "Error: --all needs a search term"* ]]
  run -2 invoke_my hc rm --all '   ' <<<y
  run -0 invoke_my hc rm --all missing <<<y
  [[ $output != *'[y/N]'* ]]
  run -0 invoke_my hc rm --all unwanted <<<n
  run -0 invoke_my hc rm --all unwanted </dev/null
  run -0 invoke_my hc rm --all unwanted < <(printf y)
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "rm after -- searches for a literal --all, in fzf unless --all comes first" {
  echo 'git fetch --all' >>"$HISTFILE"
  local args
  for args in '-- git --all' 'git -- --all'; do
    # shellcheck disable=SC2086
    run -130 invoke_my hc rm $args <<<y
    grep -Fxq 'git --all' args
  done
  grep -Fxq 'git fetch --all' "$HISTFILE"
  rm candidates
  run -0 --separate-stderr invoke_my hc rm --all -- --all <<<y
  [[ $output == 'git fetch --all' && ! -e candidates ]]
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "list only reads and rejects the former --delete" {
  touch notes
  cp "$HISTFILE" original
  echo "$HOME/notes" | tee .config/my/files >.config/my/dirs
  run -0 invoke_my hc list unwanted <<<y
  [[ $output == 'echo unwanted' ]]
  run -2 invoke_my hc list unwanted --delete <<<y
  [[ $output == "Error: unknown flag: --delete"* ]]
  run -2 invoke_my hd list notes --delete <<<y
  run -2 invoke_my hf list notes --delete <<<y
  cmp original "$HISTFILE"
  cmp <(echo "$HOME/notes") .config/my/dirs
  cmp <(echo "$HOME/notes") .config/my/files
}

@test "rm --all stops when it cannot print the preview or confirmation" {
  run -1 bash -c 'source "$HOME/.config/shell/profile"; my hc rm --all unwanted 1</dev/null' <<<y
  [[ $output != *'[y/N]'* ]]
  run -1 bash -c 'source "$HOME/.config/shell/profile"; my hc rm --all unwanted 2</dev/null' <<<y
  diff -u <(echo 'echo unwanted') "$HISTFILE"
}

@test "an incomplete UTF-8 search term cannot delete part of a Unicode match" {
  echo 'echo 日本語' >"$HISTFILE"
  run -2 invoke_my hc rm --all $'\x97' <<<y
  diff -u <(echo 'echo 日本語') "$HISTFILE"
}

@test "copy preserves a multiline command with a trailing newline" {
  printf '#1740000001\nfirst\nsecond\n\n' >"$HISTFILE"
  printf 'first\nsecond\n\0' >selection
  run -0 "$my" hc copy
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
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my hc copy && [[ $PWD == "$HOME" ]]'
  cmp <(printf 'echo unwanted') clipboard
}

fresh_home() {
  export HOME="$BATS_TEST_TMPDIR/fresh home"
  mkdir "$HOME"
  cd -- "$HOME" || return
}

@test "the first visit and the first opened file create a private ~/.config/my in an empty home" {
  fresh_home
  touch note
  "$my" --record "$HOME"
  EDITOR=true "$my" open note
  diff -u <(echo "$HOME") .config/my/dirs
  diff -u <(echo "$HOME/note") .config/my/files
  [[ $(find .config/my -prune -perm 700) == .config/my ]]
  diff -u <(printf '%s\n' .config note) <(ls -A)
}

@test "concurrent first visits in an empty home are all kept and a repeated visit moves to the top" {
  fresh_home
  local i pid
  local -a pids=()
  mkfifo start
  exec 4<>start
  for i in {10..29}; do
    { read -r <&4 && "$my" --record "$HOME/$i"; } &
    pids+=("$!")
  done
  printf '\n%.0s' {10..29} >&4
  for pid in "${pids[@]}"; do wait "$pid"; done
  diff -u <(printf '%s\n' "$HOME"/{10..29}) <(sort .config/my/dirs)
  "$my" --record "$HOME/15"
  [[ $(head -1 .config/my/dirs) == "$HOME/15" ]]
  diff -u <(printf '%s\n' "$HOME"/{10..29}) <(sort .config/my/dirs)
}

@test "a visit that cannot be recorded is reported once and leaves cd, Tab and command history alone" {
  mkdir visited
  rmdir .config/my
  touch .config/my
  printf '%s\n' '#1' 'echo one' '#2' 'echo one' >"$HISTFILE"
  cp "$HISTFILE" original
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cdls "$HOME/visited"; echo "cdls=$?"' \
    'COMP_WORDS=(my ip ""); COMP_CWORD=2; __complete_my; echo "choices=${COMPREPLY[*]}"' \
    'rm "$HOME/.config/my"' \
    'pwd' |
    bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
  [[ $(grep -c '\.config/my: not a directory' shell.err) == 1 ]]
  grep -Fx cdls=0 shell.out
  grep -Fx 'choices=global local' shell.out
  cmp original <(head -4 "$HISTFILE")
  [[ $(cat .config/my/dirs) == "$HOME/visited" ]]
}

@test "concurrent prompt updates preserve both visits and keep a history symlink" {
  touch visits
  ln -s "$HOME/visits" .config/my/dirs
  local path pid
  local -a pids=()
  for path in first second first; do
    "$my" --record "$path" &
    pids+=("$!")
  done
  for pid in "${pids[@]}"; do wait "$pid"; done
  [[ -L .config/my/dirs ]]
  diff -u <(printf '%s\n' "$HOME/first" "$HOME/second") <(sort visits)
}

@test "copy passes the query to fzf and copies a literal command without executing it or adding a newline" {
  # shellcheck disable=SC2016
  local cmd='echo $(touch ran) 日本語'
  printf '%s\n' "$cmd" 'ls' "$cmd" >"$HISTFILE"
  printf '%s\0' "$cmd" >selection
  run -0 invoke_my history command copy echo 日本語
  grep -Fxq 'echo 日本語' args
  cmp <(printf '%s\0%s' "$cmd" ls) candidates
  cmp <(printf %s "$cmd") clipboard
  [[ ! -e ran ]]
}

@test "rm removes all exact matches for the marked commands and keeps new appends" {
  printf '%s\n' 'git show a.b' 'ls' 'git show axb' 'git show a.b' >"$HISTFILE"
  printf '%s\0' 'ls' 'git show a.b' >selection
  printf '%s\n' 'echo concurrent' 'ls' >append
  run -0 invoke_my hc rm git <<<y
  [[ $output == *"3 matching history entries"* ]]
  grep -Fxq -- --multi args
  grep -Fq 'Tab: select multiple' args
  grep -Fxq git args
  diff -u <(printf '%s\n' 'git show axb' 'echo concurrent' ls) "$HISTFILE"
}

@test "rm keeps timestamped multiline records together and preserves a history symlink" {
  mv "$HISTFILE" original
  ln -s "$PWD/original" "$HISTFILE"
  printf '%s\n' '#1740000001' 'echo one' 'echo two' '#1740000002' 'echo two' >original
  printf 'echo one\necho two\0' >selection
  run -0 invoke_my hc rm <<<Y
  cmp <(printf 'echo two\0echo one\necho two') candidates
  [[ -L $HISTFILE ]]
  diff -u <(printf '%s\n' '#1740000002' 'echo two') original
}

@test "Esc, declining deletion and EOF leave the clipboard and history alone" {
  echo untouched >clipboard
  run -130 invoke_my history command copy
  run -130 invoke_my hc rm <<<y
  printf 'echo unwanted\0' >selection
  run -0 invoke_my hc rm <<<n
  run -0 invoke_my hc rm </dev/null
  diff -u <(echo 'echo unwanted') "$HISTFILE"
  diff -u <(echo untouched) clipboard
}

@test "rm refuses to overwrite an edit made in another pane" {
  echo 'echo other' >replace
  printf 'echo unwanted\0' >selection
  run -1 invoke_my hc rm <<<y
  [[ $output == *"History changed"* ]]
  cmp replace "$HISTFILE"
}

@test "rm and clean leave mixed timestamp formats alone when command boundaries are ambiguous" {
  printf '%s\n' 'ls' '#1740000001' 'echo one' 'echo two' >"$HISTFILE"
  cp "$HISTFILE" original
  run -1 invoke_my hc rm <<<y
  [[ $output == *"my hc edit"* ]]
  run -1 invoke_my hc rm --all one <<<y
  [[ $output == *"my hc edit"* ]]
  run -1 invoke_my hc clean
  [[ $output == *"my hc edit"* ]]
  cmp original "$HISTFILE"
  [[ ! -e candidates ]]
}

@test "history purge confirms all saved histories once without showing their contents or deleting the work" {
  branch_repo
  git switch -qc topic
  git reflog show --all >before
  mkdir confidential
  echo keep >confidential/note
  echo "$HOME/confidential" | tee .config/my/dirs >.config/my/session
  echo "$HOME/confidential/note" >.config/my/files
  printf '%s\n' '#1' 'echo secret' 'echo extra' '#2' 'echo secret' '#3' 'echo secret' >"$HISTFILE"
  run -0 "$my" history purge <<<Y
  [[ $output == *'[y/N]'* && $output != *'[y/N]'*'[y/N]'* ]]
  [[ $output == *"$HISTFILE"* && $output == *"$HOME/.config/my/dirs"* && $output == *"$HOME/.config/my/files"* ]]
  grep -Eq '^command +3 entries ' <<<"$output"
  [[ $output != *'echo secret'* && $output != *confidential* && ! -e candidates ]]
  local path
  for path in "$HISTFILE" .config/my/dirs .config/my/files; do
    [[ -f $path && ! -s $path ]]
  done
  cmp <(echo keep) confidential/note
  cmp <(echo "$HOME/confidential") .config/my/session
  cmp before <(git reflog show --all)
}

@test "history purge requires confirmation and rejects extra arguments and bypass flags" {
  echo /work >.config/my/dirs
  echo /note >.config/my/files
  run -0 "$my" h purge <<<n
  run -0 "$my" history purge </dev/null
  run -0 "$my" hc purge < <(printf y)
  run -2 "$my" h purge extra <<<y
  run -2 "$my" hc purge -y <<<y
  run -2 "$my" history purge --yes <<<y
  cmp <(echo 'echo unwanted') "$HISTFILE"
  cmp <(echo /work) .config/my/dirs
  cmp <(echo /note) .config/my/files
}

@test "purging one history leaves the others intact and keeps history symlinks" {
  mv "$HISTFILE" commands
  ln -s "$HOME/commands" "$HISTFILE"
  echo /work >.config/my/dirs
  echo /note >.config/my/files
  run -0 "$my" history command purge <<<y
  [[ -L $HISTFILE && -f commands && ! -s commands ]]
  cmp <(echo /work) .config/my/dirs
  cmp <(echo /note) .config/my/files
  echo 'echo keep' >commands
  unset HISTFILE
  run -0 "$my" hd purge <<<y
  [[ -f .config/my/dirs && ! -s .config/my/dirs ]]
  cmp <(echo /note) .config/my/files
  echo /other >.config/my/dirs
  run -0 "$my" history file purge <<<y
  [[ -f .config/my/files && ! -s .config/my/files ]]
  cmp <(echo /other) .config/my/dirs
  cmp <(echo 'echo keep') commands
}

@test "history purge skips missing or empty files outside Bash without creating them or prompting" {
  mv "$HISTFILE" original
  touch .config/my/dirs
  run -0 "$my" h purge </dev/null
  [[ $output != *'[y/N]'* && ! -e $HISTFILE && ! -e .config/my/files ]]
  run -0 "$my" history directory purge </dev/null
  [[ $output != *'[y/N]'* && -f .config/my/dirs ]]
  run -0 "$my" hf purge </dev/null
  [[ $output != *'[y/N]'* && ! -e .config/my/files ]]
}

@test "history purge validates all targets before changing any history" {
  echo /work >.config/my/dirs
  mkdir .config/my/files
  run -1 "$my" history purge <<<y
  [[ $output != *'[y/N]'* ]]
  cmp <(echo 'echo unwanted') "$HISTFILE"
  rmdir .config/my/files
  HOME='' run -1 "$my" hd purge <<<y
  [[ $output == *HOME* && $output != *'[y/N]'* ]]
  unset HISTFILE
  run -1 "$my" hc purge <<<y
  [[ $output == *HISTFILE* ]]
  run -1 "$my" h purge <<<y
  [[ $output == *HISTFILE* && $output != *'[y/N]'* ]]
  cmp <(echo /work) .config/my/dirs
}

@test "initialized Bash clears live commands only after confirming purge, even with no saved commands" {
  bash --noprofile --norc -es -- "$my" <<'SH'
eval "$("$1" init bash)"
history -s 'echo unsaved'
my hc purge <<<n
[[ $(history) == *'echo unsaved'* ]]
my h purge <<<y
[[ -z $(history) && ! -s $HISTFILE ]]
history -s 'echo new'
my hc purge <<<y
[[ -z $(history) && ! -s $HISTFILE ]]
SH
}

@test "the next prompt records new commands and the current directory after purge" {
  echo /old >.config/my/dirs
  printf '%s\n' 'echo old' 'my h purge <<<y' 'echo fresh' ' history -w after' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(echo 'echo fresh') <(saved_commands)
  diff -u "$HISTFILE" after
  diff -u <(echo "$PWD") .config/my/dirs
}

@test "clean --startup protects undated lines and deduplicates complete commands while it marks them" {
  printf '%s\n' "echo 'a" "end' " "echo 'b" "end' " '#1' 'ls' '#2' "echo 'c" "end'" '#3' 'ls' >"$HISTFILE"
  run -0 invoke_my hc clean --startup
  [[ $output == *"1 duplicate"* ]]
  diff -u <(printf '%s\n' '#0' "echo 'a" '#0' "end' " '#0' "echo 'b" '#0' "end' " \
    '#2' "echo 'c" "end'" '#3' 'ls') "$HISTFILE"
  ln "$HISTFILE" original
  run -0 invoke_my history command clean --startup
  [[ $output == *"0 duplicate"* && $HISTFILE -ef original ]]
}

@test "clean --startup leaves a dated file with a few duplicates in place" {
  printf '#%s\nls\n' 1 2 3 >"$HISTFILE"
  ln "$HISTFILE" original
  run -0 invoke_my hc clean --startup
  [[ $output == *"0 duplicate"* && $HISTFILE -ef original ]]
  run -0 invoke_my hc clean
  [[ $output == *"2 duplicate"* ]]
  diff -u <(printf '%s\n' '#3' 'ls') "$HISTFILE"
}

@test "parallel clean --startup runs on a large history print nothing and keep every unique command" {
  for i in $(seq 20000); do printf '#%d\necho repeat\n' "$i"; done >"$HISTFILE"
  printf '#20001\necho unique\n' >>"$HISTFILE"
  for i in 1 2 3 4 5 6; do
    invoke_my hc clean --startup >/dev/null 2>"clean-$i.log" &
  done
  wait
  cat clean-*.log >errors
  [[ ! -s errors ]]
  diff -u <(printf '%s\n' 'echo repeat' 'echo unique') <(saved_commands)
}

@test "Bash records both command history spellings and their queries after deleting a saved entry" {
  printf 'echo unwanted\0' >selection
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    'my hc' \
    'my history command list keep' \
    'my hc rm unwanted <<<y' \
    ' my hc list private' \
    'history' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(printf '%s\n' 'echo keep' 'my hc' 'my history command list keep' 'my hc rm unwanted <<<y') <(saved_commands)
  diff -u "$HISTFILE" after
}

@test "my hd lists newest first and deletes only confirmed directory matches" {
  printf '%s\n' '/My Repo/src' '/other' '/My Repo/src' >.config/my/dirs
  HISTFILE='' run -0 invoke_my history directory list
  [[ $output == $'/My Repo/src\n/other' ]]
  run -0 invoke_my hd rm --all SRC 'my repo' <<<n
  [[ $output == *"Delete 2 matching history entries?"* ]]
  run -0 invoke_my hd rm --all SRC 'my repo' <<<y
  [[ $(cat .config/my/dirs) == /other ]]
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
  run -2 invoke_my hd rm --all
  [[ $output == *"my hd rm "* ]]
  run -2 invoke_my history directory rm --all
  [[ $output == *"my history directory rm "* ]]
}

@test "my hd copy and rm use the directory picker and preserve spaces" {
  printf '%s\n' '/work dir ' '/other' >.config/my/dirs
  printf '/work dir \0' >selection
  run -0 invoke_my hd copy work
  diff -u <(printf '/work dir ') clipboard
  cmp <(printf '/work dir \0/other') candidates
  run -0 invoke_my history directory rm <<<y
  [[ $(cat .config/my/dirs) == /other ]]
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my hd cd and cd without an argument pick from the other existing visits on the whole screen" {
  mkdir 'work dir'
  ln -s . here
  printf '%s\n' "$HOME" "$HOME/here" "$HOME/work dir" /gone >.config/my/dirs
  run -130 invoke_my hd cd
  [[ $(cat candidates) == "$HOME/work dir" ]]
  diff -u <(printf '%s\n' --prompt 'Directory > ' --query '' \
    --scheme=path --tiebreak=pathname,index --keep-right --filepath-word --height 100%) args
  echo "$HOME/work dir" >selection
  touch 'work dir/child'
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --rcfile "$HOME/.config/shell/profile" -ic '
    eval "$(my init bash)"
    cd && pwd
  '
  [[ $output == *child* && ${lines[-1]} == "$HOME/work dir" ]]
}

@test "changing directory keeps a visit to an unplugged disk" {
  mkdir -p disk/work other
  printf '%s\n' "$HOME/disk/work" "$HOME/other" >.config/my/dirs
  mv disk unplugged
  # shellcheck disable=SC2016
  bash -c 'source "$HOME/.config/shell/profile"; cdls other'
  grep -Fx "$HOME/disk/work" .config/my/dirs
  run -130 invoke_my hd cd
  [[ $(cat candidates) == "$HOME/other" ]]
  mv unplugged disk
  run -130 invoke_my hd cd
  diff -u .config/my/dirs candidates
}

@test "my hd edit targets the directory file and clean keeps the newest existing paths" {
  mkdir 'work ' other
  printf '%s\n' "$HOME/work " "$HOME/gone" "$HOME/other" "$HOME/work " | EDITOR="tee" "$my" hd edit >/dev/null
  run -0 invoke_my history directory clean
  diff -u <(printf '%s\n' "$HOME/work " "$HOME/other") .config/my/dirs
  [[ $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my hf searches, copies and forgets paths without deleting files or changing other histories" {
  touch 'My Notes '
  echo /keep >.config/my/dirs
  printf '%s\n' "$HOME/My Notes " /other "$HOME/My Notes " >.config/my/files
  HISTFILE='' run -0 invoke_my history file list
  [[ $output == "$HOME/My Notes "$'\n/other' ]]
  printf '%s\0' "$HOME/My Notes " >selection
  run -0 invoke_my hf copy notes
  cmp <(printf '%s' "$HOME/My Notes ") clipboard
  run -0 invoke_my hf rm <<<n
  [[ $output == *"Delete 2 matching history entries?"* ]]
  run -0 invoke_my hf rm --all NOTES my <<<y
  [[ $output == *"Delete 2 matching history entries?"* ]]
  [[ -f 'My Notes ' && $(cat .config/my/files) == /other ]]
  [[ $(cat .config/my/dirs) == /keep && $(cat "$HISTFILE") == 'echo unwanted' ]]
}

@test "my hf edit opens the file list and clean preserves distinct regular files in order" {
  touch 'first ' second
  printf '%s\n' "$HOME/first " "$HOME" "$HOME/gone" "$HOME/second" "$HOME/first " | EDITOR="tee" "$my" hf edit >/dev/null
  run -0 invoke_my history file clean
  diff -u <(printf '%s\n' "$HOME/first " "$HOME/second") .config/my/files
}

@test "my hf open filters stale paths, forwards the query and promotes the selected file" {
  touch first 'my notes'
  printf '%s\n' "$HOME/first" "$HOME/gone" "$HOME/my notes" >.config/my/files
  run -130 invoke_my hf open
  printf '%s\n' "$HOME/my notes" >selection
  cat >.local/bin/record <<'SH'
#!/bin/bash
printf '%s\n' "$@" >opened
SH
  chmod +x .local/bin/record
  EDITOR=record "$my" history file open my notes
  diff -u <(printf '%s\n' --prompt 'File > ' --query 'my notes' \
    --scheme=path --tiebreak=pathname,index --keep-right --filepath-word) args
  diff -u <(printf '%s\n' "$HOME/first" "$HOME/my notes") candidates
  cmp selection opened
  diff -u <(printf '%s\n' "$HOME/my notes" "$HOME/first" "$HOME/gone") .config/my/files
}

@test "my hr keeps nested repositories and skips visits inside linked worktrees" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local root
  root=$(pwd -P)
  git init -q 'App Repo'
  git -C 'App Repo' -c user.name=test -c user.email=test@example.org commit -qm initial --allow-empty
  git -C 'App Repo' worktree add -q --detach "$root/linked"
  git init -q --separate-git-dir="$root/nested.git" 'App Repo/nested'
  mkdir 'App Repo/src' 'App Repo/tests' linked/docs ordinary
  printf '%s\n' "$root/ordinary" "$root/App Repo/src" "$root/linked/docs" "$root/gone" \
    "$root/App Repo/nested" "$root/App Repo/tests" >.config/my/dirs
  run -0 invoke_my hr list
  diff -u <(printf '%s\n' "$root/App Repo" "$root/App Repo/nested") <(printf '%s\n' "$output")
  run -0 invoke_my history repository list APP nested
  [[ $output == "$root/App Repo/nested" ]]
  run -0 invoke_my hd list --repo src
  [[ -z $output ]]
  run -0 invoke_my history directory list --repo linked
  [[ -z $output ]]
}

@test "my hr ignores a worktree-only visit that my wt, my hd and my go still show" {
  branch_repo
  local linked
  linked="$(pwd -P)/.worktrees/topic"
  git worktree add -qb topic "$linked"
  echo "$linked" >.config/my/dirs
  run -0 invoke_my hr list
  [[ -z $output ]]
  run -1 invoke_my hr cd
  [[ $output == 'History is empty.' ]]
  run -1 invoke_my hr copy
  [[ $output == 'History is empty.' ]]
  run -0 invoke_my hd list
  [[ $output == "$linked" ]]
  run -0 invoke_my wt list
  [[ $output == *"$linked"* ]]
  cd "$BATS_TEST_TMPDIR" || return
  run -130 invoke_my go
  tr '\0' '\n' <candidates | grep -Fxq $'[wt] topic  clean\t'"$linked"
}

@test "repository history has no mutating actions and preserves literal directory searches" {
  echo /work/--repo >.config/my/dirs
  for action in rm clean purge edit open; do
    run -1 invoke_my hr "$action"
    [[ $output == 'History is empty.' ]]
  done
  run -2 invoke_my hr list work --delete <<<y
  run -0 invoke_my hd list -- --repo
  [[ $output == /work/--repo ]]
  [[ $(cat .config/my/dirs) == /work/--repo ]]
}

@test "my hr picks roots for copy and cd in the calling shell" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  local repo
  repo="$(pwd -P)/my repo"
  git init -q "$repo"
  mkdir "$repo/src"
  echo "$repo/src" >.config/my/dirs
  run -130 invoke_my hr cd
  printf '%s\0' "$repo" >selection
  run -0 invoke_my history repository copy my repo
  cmp <(printf %s "$repo") clipboard
  cmp clipboard candidates
  grep -Fxq 'my repo' args
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my hr cd repo >/dev/null && pwd -P'
  [[ $output == "$repo" ]]
  cd "$repo/src" || return
  run -130 invoke_my hr cd
  [[ $(cat candidates) == "$repo" ]]
  cd "$repo" || return
  run -1 invoke_my hr cd
  [[ $output == 'History is empty.' ]]
}

branch_repo() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  git init -q -b main
  git config user.name test
  git config user.email test@example.org
  GIT_COMMITTER_DATE='2024-01-01T00:00:00Z' git commit -qm initial --allow-empty
}

@test "my hb keeps the latest switch per local branch and skips detached, deleted and unused names" {
  branch_repo
  git branch unused
  git switch -qc feature/login
  git switch -qc gone
  git switch -qc fix/auth
  git switch -q --detach
  git switch -q feature/login
  git branch -d gone
  run -0 invoke_my hb list
  [[ $output == $'* feature/login\nfix/auth\nmain' ]]
  run -0 invoke_my history branch list AUTH
  [[ $output == fix/auth ]]
  git switch -q --detach
  run -0 invoke_my hb list
  [[ $output == $'feature/login\nfix/auth\nmain' ]]
}

@test "my hb list --all merges checkout times and keeps worktree order for ties" {
  branch_repo
  GIT_COMMITTER_DATE='2024-01-02T00:00:00Z' git worktree add -qb side 'side tree'
  GIT_COMMITTER_DATE='2024-01-03T00:00:00Z' git switch -qc local
  GIT_COMMITTER_DATE='2024-01-04T00:00:00Z' git -C 'side tree' switch -qc latest
  GIT_COMMITTER_DATE='2024-01-04T00:00:00Z' git worktree add -qb new 'new tree'
  git commit -qm later --allow-empty
  run -0 invoke_my hb list
  [[ $output == $'* local\nmain' ]]
  run -0 invoke_my hb list --all
  [[ $output == $'new\nlatest\n* local\nside\nmain' ]]
  printf 'latest\0' >selection
  run -0 invoke_my hb copy --all
  cmp <(printf latest) clipboard
}

@test "my hb list --all reports a failed reflog without printing partial history" {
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
  run -42 --separate-stderr invoke_my hb list --all
  [[ -z $output ]]
}

@test "my hb copy uses raw names and cd respects cancellation, Git changes and linked worktrees" {
  branch_repo
  git switch -qc topic
  git worktree add -qb linked 'side tree'
  printf 'topic\0' >selection
  run -0 invoke_my history branch copy topic
  cmp <(printf topic) clipboard
  grep -Fxq topic args
  mv selection previous
  run -130 invoke_my hb cd
  [[ $(git branch --show-current) == topic ]]
  printf 'main\0' >selection
  run -0 invoke_my hb cd
  [[ $(git branch --show-current) == main ]]
  printf 'linked\0' >selection
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; my hb cd linked >/dev/null && pwd -P'
  [[ $output == "$(pwd -P)/side tree" ]]
  [[ $(git branch --show-current) == main ]]
}

@test "my hb has no mutating actions and reports Git errors without a traceback" {
  run -128 invoke_my hb list
  [[ $output != *Traceback* ]]
  branch_repo
  git switch -qc topic
  git switch -q main
  run -2 invoke_my hb list main --delete <<<y
  for action in edit rm clean purge switch open; do
    run -130 invoke_my hb "$action"
    grep -Fxq "$action" args
  done
  [[ $(git branch --show-current) == main ]]
}

@test "clean leaves both histories intact when a path cannot be inspected" {
  ln -s loop loop
  printf '%s\n' "$HOME/gone" "$HOME/loop" "$HOME/loop" >original
  cp original .config/my/dirs
  cp original .config/my/files
  run -1 invoke_my hd clean
  [[ "$output" == *"$HOME/loop"* ]]
  run -1 invoke_my hf clean
  [[ "$output" == *"$HOME/loop"* ]]
  cmp original .config/my/dirs
  cmp original .config/my/files
}

@test "my hc pick prints the selected command without copying or running it" {
  printf '%s\n' 'touch ran' ls make 'echo hello' 'touch ran' >"$HISTFILE"
  printf 'touch ran\0' >selection
  run -0 invoke_my hc pick touch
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
my_readline hc pick --stdin < <(HISTTIMEFORMAT= history) || exit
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
my_readline hc pick --stdin < <(HISTTIMEFORMAT= history) && exit 1
[[ $READLINE_LINE == 'part done' && $READLINE_POINT == 4 ]]
SH
  [[ -e candidates ]]
}
