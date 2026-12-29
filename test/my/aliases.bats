#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export HOME="$BATS_TEST_TMPDIR/home" HOMEBREW_PREFIX="$BATS_TEST_TMPDIR/empty"
  export HISTFILE="$HOME/.bash_history"
  mkdir -p "$HOME/.config/shell" "$HOME/.local/bin"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  cd -- "$HOME" || return
  cat >.local/bin/record <<'SH'
#!/bin/bash
printf '%s\n' "$@" >opened
SH
  chmod +x .local/bin/record
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -ic "EDITOR=record; $1"
}

@test "interactive Bash defines vim, f and md and leaves cd free to go home quietly" {
  run -0 interactive 'alias vim f md'
  mkdir child
  cd child || return
  # shellcheck disable=SC2016
  run -0 --separate-stderr interactive '
    ! alias cd && cd >output && [[ $PWD == "$HOME" && ! -s child/output ]]'
}

@test "interactive Bash keeps Git shortcuts as aliases for my" {
  run -0 interactive 'alias git_worktree git_worktree_purge git_delete_remote_closed_branches'
  grep -Fxq "alias git_worktree='my worktree'" <<<"$output"
  grep -Fxq "alias git_worktree_purge='my worktree purge'" <<<"$output"
  grep -Fxq "alias git_delete_remote_closed_branches='my branch purge --remote'" <<<"$output"
  run -0 interactive 'git_delete_remote_closed_branches -y --help && git_worktree_purge --help'
  [[ $output == *"my branch purge"*"my worktree purge"* ]]
}

@test "copy pipes its input and arguments to the clipboard command" {
  # shellcheck disable=SC2016
  printf '%s\n' '#!/bin/bash' 'printf "%s\n" "$@"' cat >.local/bin/pbcopy
  chmod +x .local/bin/pbcopy
  run -0 --separate-stderr interactive $'\necho text | copy -pboard find'
  [[ $output == *$'-pboard\nfind\ntext' ]]
}

@test "my cd .. and my cd - list files, Git status and the destination once" {
  mkdir 'work dir'
  touch parent
  git init -q -b my-cd-test 'work dir'
  touch 'work dir/child'
  cd 'work dir' || return
  # shellcheck disable=SC2016
  run -0 --separate-stderr interactive '
    cdls() { return 42; }
    my cd .. && [[ $PWD == "$HOME" ]] &&
    my cd - && [[ $PWD == "$HOME/work dir" ]]'
  [[ $output == *parent*child*my-cd-test* ]]
  [[ $(grep -Fxc "$HOME/work dir" <<<"$output") == 1 ]]
}

@test "a failed my cd skips directory hooks and commands chained with &&" {
  mkdir locked
  chmod 000 locked
  run interactive 'exec >effects; _direnv_hook() { echo hooked; }; my cd locked && echo continued'
  chmod 700 locked
  [[ $status == 1 && ! -s effects && $output == *locked* ]]
  run -1 interactive 'exec >effects; HOME=missing cdls && echo continued'
  [[ ! -s effects ]]
}

@test "my cd accepts a directory named like an option after --" {
  mkdir -- -P
  touch -- -P/child
  run -0 interactive 'my cd -- -P && test -f child'
}

@test "my go shows the directory after a jump and skips the display for a file" {
  mkdir work
  touch work/child note
  printf '%s\n' "$HOME/work" >.mydirs
  printf '%s\n' "$HOME/note" >.recent_files
  printf '%s\n' '#!/bin/bash' 'cat selection' >.local/bin/fzf
  chmod +x .local/bin/fzf
  printf '\0[dir]\t%s/work\0' "$HOME" >selection
  run -0 --separate-stderr interactive 'my go'
  [[ $output == *child* && ${lines[-1]} == "$HOME/work" ]]
  printf '\0[file]\t%s/note\0' "$HOME" >selection
  run -0 --separate-stderr interactive 'my go >effects'
  [[ ! -s effects && $(<opened) == "$HOME/note" ]]
}

@test "vim creates a new file with spaces, records it and passes one path to the editor" {
  run -0 interactive 'vim "my notes"'
  [[ -f 'my notes' ]]
  diff -u <(printf '%s\n' "$HOME/my notes") .recent_files
  diff -u <(printf '%s\n' 'my notes') opened
}

@test "my vim treats a filename containing shell syntax as one literal argument without the profile" {
  local file='notes; touch ran'
  EDITOR="$HOME/.local/bin/record" run -0 "$my" vim "$file"
  [[ -f $file && ! -e ran ]]
  diff -u <(printf '%s\n' "$HOME/$file") .recent_files
  diff -u <(printf '%s\n' "$file") opened
}

@test "my open requires an existing file and a positive line number before launching the editor" {
  export EDITOR="$HOME/.local/bin/record"
  run -1 "$my" open 'new file'
  touch 'my file'
  run -1 "$my" open 'my file' 0
  run -1 "$my" open 'my file' 'call quit()'
  [[ ! -e 'new file' && ! -e opened && ! -e .recent_files ]]
  touch -- '-my file'
  run -0 "$my" open -- '-my file' 12
  diff -u <(printf '%s\n' './-my file' +12) opened
  diff -u <(printf '%s\n' "$HOME/-my file") .recent_files
}

@test "vim passes options and multiple files directly to the editor" {
  run -0 interactive 'vim -R'
  diff -u <(printf '%s\n' -R) opened
  run -0 interactive 'vim +12'
  diff -u <(printf '%s\n' +12) opened
  run -0 interactive 'vim "first file" second'
  diff -u <(printf '%s\n' 'first file' second) opened
  [[ ! -e ./-R && ! -e +12 && ! -e 'first file' && ! -e second && ! -e .recent_files ]]
}

@test "vim without arguments opens the selected recent file" {
  touch 'my notes'
  printf '%s\n' "$HOME/my notes" >.recent_files
  printf '%s\n' '#!/bin/bash' 'cat' >.local/bin/fzf
  chmod +x .local/bin/fzf
  run -0 interactive 'vim'
  cmp .recent_files opened
}

@test "vim passes a directory directly to the editor without touching or recording it" {
  mkdir 'work dir'
  touch -t 200001010000 'work dir'
  run -0 interactive 'vim .'
  diff -u <(printf '%s\n' .) opened
  run -0 interactive 'vim "work dir"'
  diff -u <(printf '%s\n' 'work dir') opened
  [[ ! -e .recent_files && -z $(find 'work dir' -newermt 2000-01-02) ]]
}

@test "my lists its shortcuts and each one opens the full command's help" {
  local name shortcut help usage
  run -0 "$my" --help
  help=$output
  while read -r name shortcut; do
    grep -Eq "^  $name +.*\(${shortcut}[,)]" <<<"$help"
    run -0 "$my" "$name" --help
    usage=$output
    run -0 "$my" "$shortcut" --help
    [[ $output == "$usage" ]]
  done <<'EOF'
branch b
config c
copy cp
docker d
doctor dr
env e
go g
grep f
history h
open o
port p
proxy px
replace r
vim v
worktree w
EOF
}

@test "my --help explains rm, clean and purge, and every group uses only those names for removal" {
  local name
  run -0 "$my" --help
  for name in rm clean purge; do
    grep -Eq "^  $name +Remove " <<<"$output"
  done
  for name in branch worktree 'history command' 'history directory' 'history file'; do
    # shellcheck disable=SC2086
    run -0 "$my" $name --help
    run ! grep -E '^  (delete|remove) ' <<<"$output"
  done
}
