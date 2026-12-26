#!/usr/bin/env bats

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

# Pass the words after my to the registered handler. Default to the last word.
complete_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" || exit
    COMP_WORDS=(my "$@")
    COMP_CWORD=${cursor:-$#}
    read -r -a spec <<<"$(complete -p my)"
    "${spec[-2]}" my "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}"' \
    "$BATS_TEST_DIRNAME/../../my/completion.sh" "$@"
}

@test "Tab completes all my commands and their aliases after my" {
  run -0 complete_my ""
  diff -u <(printf '%s\n' bh branch_history ch command_history dh directory_history doctor env fh file_history go ip port pt replace repository_history rh) <(sort <<<"$output")
  run -0 complete_my e
  [[ $output == env ]]
  run -0 complete_my env ""
  [[ -z $output ]]
  run -0 complete_my d
  diff -u <(printf '%s\n' dh directory_history doctor) <(sort <<<"$output")
  run -0 complete_my "do"
  [[ $output == doctor ]]
  run -0 complete_my doctor ""
  [[ -z $output ]]
  run -0 complete_my co
  [[ $output == command_history ]]
  run -0 complete_my ch
  [[ $output == ch ]]
  run -0 complete_my h
  [[ -z $output ]]
}

@test "Tab completes replace options before and after substitutions" {
  run -0 complete_my replace --y
  [[ $output == --yes ]]
  run -0 complete_my replace '*.go' 's/a/b/' --d
  [[ $output == --dry-run ]]
  cursor=4 run -0 complete_my replace '*.go' 's/a/b/' --y 's/c/d/'
  [[ $output == --yes ]]
  run -0 complete_my replace --dry-run '*.go' 's/a/b/' -y
  [[ -z $output ]]
  run -0 complete_my replace -- '*.go' --d
  [[ -z $output ]]
}

@test "Tab offers local and global only directly after my ip" {
  run -0 complete_my ip ""
  [[ $output == $'local\nglobal' ]]
  run -0 complete_my ip g
  [[ $output == global ]]
  run -0 complete_my ip local ""
  [[ -z $output ]]
}

@test "Tab offers actions and list deletion for both histories and aliases" {
  local name action
  for name in command_history ch directory_history dh; do
    run -0 complete_my "$name" ""
    # Only directories have cd.
    diff -u <(printf '%s\n' clean copy delete edit list) <(grep -vx cd <<<"$output" | sort)
    for action in edit list delete; do
      run -0 complete_my "$name" "${action:0:1}"
      [[ $output == "$action" ]]
    done
    run -0 complete_my "$name" list git show --d
    [[ $output == --delete ]]
  done
}

@test "Tab offers both clean and copy for c and distinguishes cl from co" {
  run -0 complete_my ch c
  diff -u <(printf '%s\n' clean copy) <(sort <<<"$output")
  run -0 complete_my ch cl
  [[ $output == clean ]]
  run -0 complete_my ch co
  [[ $output == copy ]]
}

@test "Tab offers nothing for unknown words or before entering a search" {
  run -0 complete_my other
  [[ -z $output ]]
  run -0 complete_my other ""
  [[ -z $output ]]
  run -0 complete_my ch other
  [[ -z $output ]]
  for action in edit list copy delete clean; do
    run -0 complete_my ch "$action" ""
    [[ -z $output ]]
  done
}

@test "Tab suggests only --delete after list search text" {
  run -0 complete_my ch list git ""
  [[ $output == --delete ]]
  run -0 complete_my ch list git show --other
  [[ -z $output ]]
  cursor=4 run -0 complete_my ch list git --d log
  [[ -z $output ]]
}

@test "Tab only offers --delete once for a nonempty list search without an initial --" {
  run -0 complete_my ch list --d
  [[ -z $output ]]
  run -0 complete_my ch list "" --d
  [[ -z $output ]]
  run -0 complete_my ch list '""' --d
  [[ -z $output ]]
  run -0 complete_my ch list git --delete ""
  [[ -z $output ]]
  run -0 complete_my ch list -- git --d
  [[ -z $output ]]
  for action in edit copy delete clean; do
    run -0 complete_my ch "$action" git --d
    [[ -z $output ]]
  done
}

@test "Tab offers open only for file history and completes its list deletion" {
  for name in file_history fh; do
    run -0 complete_my "$name" ""
    diff -u <(printf '%s\n' clean copy delete edit list open) <(sort <<<"$output")
    run -0 complete_my "$name" o
    [[ $output == open ]]
    run -0 complete_my "$name" list notes --d
    [[ $output == --delete ]]
  done
}

@test "Tab completes repository actions and keeps --delete out of repository lists" {
  for name in repository_history rh; do
    run -0 complete_my "$name" ""
    diff -u <(printf '%s\n' cd copy list) <(sort <<<"$output")
    run -0 complete_my "$name" list notes --d
    [[ -z $output ]]
  done
  for name in directory_history dh; do
    run -0 complete_my "$name" cd
    [[ $output == cd ]]
    run -0 complete_my "$name" list --r
    [[ $output == --repo ]]
    run -0 complete_my "$name" list --repo notes --d
    [[ -z $output ]]
  done
}

@test "Tab offers branch actions and --all without suggesting deletion" {
  for name in branch_history bh; do
    run -0 complete_my "$name" ""
    diff -u <(printf '%s\n' copy list switch) <(sort <<<"$output")
    for action in list copy; do
      run -0 complete_my "$name" "$action" --a
      [[ $output == --all ]]
    done
    run -0 complete_my "$name" list main --d
    [[ -z $output ]]
  done
}

@test "Tab completes port actions only in the action position" {
  for name in port pt; do
    run -0 complete_my "$name" ""
    [[ $output == $'list\nkill\nfind\nopen\ninfo\ncd\npick' ]]
    run -0 complete_my "$name" pick ""
    [[ $output == $'info\nopen\ncd' ]]
    run -0 complete_my "$name" kill ""
    [[ -z $output ]]
  done
}
