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

@test "Tab completes history after my" {
  run -0 complete_my ""
  [[ $output == history ]]
  run -0 complete_my h
  [[ $output == history ]]
}

@test "Tab offers the my history commands and completes their prefixes" {
  run -0 complete_my history ""
  diff -u <(printf '%s\n' clean copy delete edit list) <(sort <<<"$output")
  for action in edit list delete; do
    run -0 complete_my history "${action:0:1}"
    [[ $output == "$action" ]]
  done
}

@test "Tab offers both clean and copy for c and distinguishes cl from co" {
  run -0 complete_my history c
  diff -u <(printf '%s\n' clean copy) <(sort <<<"$output")
  run -0 complete_my history cl
  [[ $output == clean ]]
  run -0 complete_my history co
  [[ $output == copy ]]
}

@test "Tab offers nothing for unknown words or before entering a search" {
  run -0 complete_my other
  [[ -z $output ]]
  run -0 complete_my other ""
  [[ -z $output ]]
  run -0 complete_my history other
  [[ -z $output ]]
  for action in edit list copy delete clean; do
    run -0 complete_my history "$action" ""
    [[ -z $output ]]
  done
}

@test "Tab completes --delete after a list search, including multiple words" {
  run -0 complete_my history list git ""
  [[ $output == --delete ]]
  run -0 complete_my history list git show --d
  [[ $output == --delete ]]
  run -0 complete_my history list git show --other
  [[ -z $output ]]
}

@test "Tab only offers --delete once for a nonempty list search without an initial --" {
  run -0 complete_my history list --d
  [[ -z $output ]]
  run -0 complete_my history list "" --d
  [[ -z $output ]]
  run -0 complete_my history list '""' --d
  [[ -z $output ]]
  run -0 complete_my history list git --delete ""
  [[ -z $output ]]
  run -0 complete_my history list -- git --d
  [[ -z $output ]]
  for action in edit copy delete clean; do
    run -0 complete_my history "$action" git --d
    [[ -z $output ]]
  done
}
