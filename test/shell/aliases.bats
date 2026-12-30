#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load profile

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HOMEBREW_PREFIX="$BATS_TEST_TMPDIR/empty"
  export HISTFILE="$HOME/.bash_history"
  setup_my_profile
  mkdir "$HOME/.config/my"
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

@test "interactive Bash defines the cd, vim, f and md aliases" {
  run -0 interactive 'alias cd vim f md'
  grep -Fxq "alias cd='my cd --ls --git-status --'" <<<"$output"
  grep -Fxq "alias f='my grep --'" <<<"$output"
  grep -Fxq "alias md='my md --'" <<<"$output"
  run -1 interactive 'declare -F cdls || declare -F __my_cd'
}

@test "n uses the current directory as the Neovim project root and nr keeps automatic detection" {
  ln -s record .local/bin/nvim
  run -0 interactive 'n -R "my notes"'
  diff -u <(printf '%s\n' --here -R 'my notes') opened
  run -0 interactive 'nr -R "my notes"'
  diff -u <(printf '%s\n' -R 'my notes') opened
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

@test "cd .. and cd - list the destination and change the calling shell's directory" {
  mkdir 'work dir'
  touch parent 'work dir/child'
  cd 'work dir' || return
  # shellcheck disable=SC2016
  run -0 --separate-stderr interactive '
    cd .. && [[ $PWD == "$HOME" ]] &&
    cd - && [[ $PWD == "$HOME/work dir" ]]'
  [[ $output == *parent*child* ]]
}

@test "a failed cd skips directory hooks and commands chained with &&" {
  mkdir locked
  chmod 000 locked
  run interactive 'exec >effects; _direnv_hook() { echo hooked; }; cd locked && echo continued'
  chmod 700 locked
  [[ $status == 1 && ! -s effects && $output == *locked* ]]
}

@test "cd treats a directory named like an option as a path" {
  mkdir -- -P
  touch -- -P/child
  run -0 interactive 'cd -P && test -f child'
}

@test "vim creates a new file with spaces, records it and passes one path to the editor" {
  run -0 interactive 'vim "my notes"'
  [[ -f 'my notes' ]]
  diff -u <(printf '%s\n' "$HOME/my notes") .config/my/files
  diff -u <(printf '%s\n' 'my notes') opened
}

@test "the shell profile no longer defines ip_info" {
  run -0 bash -c 'source "$0" && ! declare -F ip_info' "$HOME/.config/shell/profile"
}

@test "watch and watch_time forward the interval and literal command arguments to my" {
  run -0 interactive 'my() { record "$@"; }; watch printf "two words" --here'
  diff -u <(printf '%s\n' watch -- printf 'two words' --here) opened
  run -0 interactive 'my() { record "$@"; }; watch_time 0.5 printf "two words"'
  diff -u <(printf '%s\n' watch -n 0.5 -- printf 'two words') opened
}
