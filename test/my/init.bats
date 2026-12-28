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

@test "interactive init binds all five keys without adding profile aliases" {
  export HISTFILE="$HOME/history"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -eic '
    alias vim=vi
    before=$(alias)
    eval "$(my init bash)"
    bind -X
    bind -s
    [[ $(alias) == "$before" ]]
  '
  grep -E '"\\C-t".*__my_insert_paths' <<<"$output"
  grep -E '"\\C-r".*__my_select_history' <<<"$output"
  grep -E '"\\ew".*my docker shell' <<<"$output"
  grep -E '"\\eo".*my hf open' <<<"$output"
  grep -E '"\\ed".*my hd cd' <<<"$output"
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
}

@test "init supplies copy without a profile and forwards its arguments and input" {
  mkdir bin
  # shellcheck disable=SC2016
  printf '%s\n' '#!/bin/sh' 'printf "%s\n" "$@"' cat >bin/pbcopy
  chmod +x bin/pbcopy
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec 'eval "$(my init bash)"; copy -pboard find' <<<text
  [[ $output == $'-pboard\nfind\ntext' ]]
}

@test "init keeps a copy alias that the user already has" {
  local value
  for value in cp 'pbcopy -pboard general'; do
    # shellcheck disable=SC2016
    run -0 bash --noprofile --norc -ec '
      shopt -s expand_aliases
      alias copy="$1"
      eval "$(my init bash)"
      [[ ${BASH_ALIASES[copy]} == "$1" ]]
      [[ -z $(declare -F cp) ]]
      declare -F copy __my_hook
    ' bash "$value"
  done
}

@test "noninteractive init leaves the prompt and key bindings alone" {
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    PROMPT_COMMAND=previous
    bind() { exit 1; }
    eval "$(my init bash)"
    [[ -z $(alias) ]]
    [[ $PROMPT_COMMAND == previous ]]
  '
}

@test "standalone navigation prints a literal path while initialized Bash enters it without the profile" {
  # shellcheck disable=SC2016
  local dir="$HOME/"'$(touch ran)'
  mkdir "$dir" bin
  printf '%s\n' "$dir" >.mydirs
  printf '%s\n' '#!/bin/bash' 'cat' >bin/fzf
  chmod +x bin/fzf
  run -0 my hd cd
  [[ $output == "$dir" ]]
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec 'eval "$(my init bash)"; my hd cd; pwd'
  [[ $output == "$dir" && ! -e ran ]]
}
