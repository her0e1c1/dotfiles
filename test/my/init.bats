#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME"
  cd -- "$HOME" || return
}

@test "my init accepts only bash and prints valid shell code" {
  run -2 my init
  run -2 my init zsh
  run -2 my init bash extra
  run -0 --separate-stderr my init bash
  [[ -z $stderr ]]
  bash -n <<<"$output"
}

@test "init pins its executable across directory changes without evaluating the checkout name" {
  # shellcheck disable=SC2016
  local checkout="a'b "'$(touch ran)'
  mkdir "$checkout"
  cp "$(type -P my)" "$checkout/my"
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    PATH=/bin:/usr/bin
    eval "$("$1/my" init bash)"
    cd /
    my --help
  ' bash "$checkout"
  [[ $output == *"Usage:"* && ! -e ran ]]
}

@test "a second init keeps one directory hook and the existing prompt command" {
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -ic '
    PROMPT_COMMAND=previous
    eval "$(my init bash)"
    eval "$(my init bash)"
    printf "%s" "$PROMPT_COMMAND"
  '
  [[ $output == '__my_hook;previous' ]]
}

@test "interactive init leaves aliases, key bindings and history to the profile" {
  export HISTFILE="$HOME/history"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -eic '
    settings() { alias; bind -X; bind -s; }
    before=$(settings)
    eval "$(my init bash)"
    [[ $(settings) == "$before" && -z $(declare -F copy) ]]
  '
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
}

@test "noninteractive init leaves the prompt alone" {
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    PROMPT_COMMAND=previous
    eval "$(my init bash)"
    [[ $PROMPT_COMMAND == previous ]]
  '
}

@test "standalone navigation prints a literal path and Bash enters it without calling an unrelated cdls" {
  # shellcheck disable=SC2016
  local dir="$HOME/"'$(touch ran)'
  mkdir -p "$dir" bin .config/my
  printf '%s\n' "$dir" >.config/my/dirs
  printf '%s\n' '#!/bin/bash' 'cat' >bin/fzf
  chmod +x bin/fzf
  run -0 my hd cd
  [[ $output == "$dir" ]]
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    cdls() { return 42; }
    eval "$(my init bash)"
    my hd cd
    pwd
  '
  [[ $output == "$dir" && ! -e ran ]]
}

@test "the shell rejects unknown actions and never runs a reply from a failed command" {
  bash -e <<'SH'
eval "$(my init bash)"
fake_my() {
  case $2 in
  unknown) printf 'touch ran\0' >&3 ;;
  incomplete) printf 'readline\0changed\0' >&3 ;;
  failure) printf 'cd\0/\0' >&3; return 42 ;;
  esac
}
__my_bin=fake_my
READLINE_LINE=original READLINE_POINT=3
my unknown && exit 1
my incomplete && exit 1
my failure || status=$?
[[ $status == 42 && $PWD == "$HOME" && ! -e ran ]]
[[ $READLINE_LINE == original && $READLINE_POINT == 3 ]]
SH
}

@test "Bash sends empty and multiline editor arguments literally and preserves standard output" {
  run -0 bash -e <<'SH'
eval "$(my init bash)"
editor() { printf '<%s>\n' "$@"; }
EDITOR=editor
my vim -- '' $'line\nbreak' '$(touch ran)'
SH
  [[ $output == $'<>\n<line\nbreak>\n<$(touch ran)>' && ! -e ran ]]
}
