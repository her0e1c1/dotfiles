#!/usr/bin/env bats

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

# Pass the words after my to the registered handler, with the cursor on the last word.
complete_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" 2>/dev/null
    COMP_WORDS=(my "$@")
    COMP_CWORD=$#
    read -r -a spec <<<"$(complete -p my)"
    "${spec[-2]}" my "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}"' \
    "$BATS_TEST_DIRNAME/../home/.config/shell/completion.sh" "$@"
}

@test "Tab completes both words of my history edit" {
  run -0 complete_my ""
  [[ $output == history ]]
  run -0 complete_my hi
  [[ $output == history ]]
  run -0 complete_my history ""
  [[ $output == edit ]]
  run -0 complete_my history ed
  [[ $output == edit ]]
}

@test "Tab offers nothing for unknown words or after my history edit" {
  run -0 complete_my other
  [[ -z $output ]]
  run -0 complete_my other ""
  [[ -z $output ]]
  run -0 complete_my history other
  [[ -z $output ]]
  run -0 complete_my history edit ""
  [[ -z $output ]]
}
