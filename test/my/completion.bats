#!/usr/bin/env bats

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

# Pass the words after my to the registered handler, with the cursor at the last one.
complete_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" || exit
    COMP_WORDS=(my "$@")
    COMP_CWORD=$#
    read -r -a spec <<<"$(complete -p my)"
    "${spec[-2]}" my "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}"' \
    "$BATS_TEST_DIRNAME/../../my/completion.sh" "$@"
}

@test "Tab completes the full command names after my" {
  run -0 complete_my ""
  diff -u <(printf '%s\n' branch_history command_history directory_history doctor env file_history go help ip port replace repository_history worktree) <(sort <<<"$output")
  run -0 complete_my co
  [[ $output == command_history ]]
  run -0 complete_my h
  [[ $output == help ]]
}

@test "Tab offers the same actions for a command and its alias" {
  local name actions names
  while read -r names actions; do
    for name in ${names//,/ }; do
      run -0 complete_my "$name" ""
      [[ $(sort <<<"$output" | xargs) == "$actions" ]]
    done
  done <<'EOF'
command_history,ch clean copy delete edit list
directory_history,dh cd clean copy delete edit list
file_history,fh clean copy delete edit list open
repository_history,rh cd copy list
branch_history,bh copy list switch
port,pt cd find info kill list open pick
ip global local
EOF
  run -0 complete_my ch cl
  [[ $output == clean ]]
  run -0 complete_my ip g
  [[ $output == global ]]
  run -0 complete_my pt pick ""
  [[ $output == $'info\nopen\ncd' ]]
}

@test "Tab offers nothing for unknown words and free text" {
  local line
  local -a words
  for line in other 'other ' 'ch other' 'ch list ' 'ch copy git ' 'pt kill ' 'pt pick cd ' 'ip local ' 'env ' 'go '; do
    # The dot keeps the empty word after a trailing space.
    IFS=' ' read -r -a words <<<"$line."
    words[-1]=${words[-1]%.}
    run -0 complete_my "${words[@]}"
    [[ -z $output ]]
  done
}

@test "Tab completes the flags of a list after a hyphen, but not after --" {
  local name
  for name in ch dh fh; do
    run -0 complete_my "$name" list git show --d
    [[ $output == --delete ]]
    run -0 complete_my "$name" list --d
    [[ $output == --delete ]]
  done
  run -0 complete_my ch list -- git --d
  [[ -z $output ]]
  for name in list copy; do
    run -0 complete_my bh "$name" --a
    [[ $output == --all ]]
  done
  # Repository and branch lists are read-only.
  for name in 'dh list --repo' 'rh list' 'bh list'; do
    # shellcheck disable=SC2086
    run -0 complete_my $name --d
    [[ -z $output ]]
  done
}

@test "Tab completes replace flags before, between and after the arguments" {
  run -0 complete_my replace --y
  [[ $output == --yes ]]
  run -0 complete_my replace '*.go' 's/a/b/' --d
  [[ $output == --dry-run ]]
  # Only one of the two makes sense.
  run -0 complete_my replace --dry-run '*.go' 's/a/b/' --y
  [[ -z $output ]]
  run -0 complete_my replace -- '*.go' --d
  [[ -z $output ]]
}

@test "Tab passes quotes and shell syntax on as plain text" {
  local word
  # shellcheck disable=SC2016
  for word in '"git' "'" '$(touch "$BATS_TEST_TMPDIR/ran")' ';' '""'; do
    run -0 complete_my ch list "$word" --d
    [[ $output == --delete ]]
  done
  [[ ! -e $BATS_TEST_TMPDIR/ran ]]
}
