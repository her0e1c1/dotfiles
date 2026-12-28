#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

complete_my() {
  # shellcheck disable=SC2016
  PATH="$BATS_TEST_DIRNAME/../../my/bin:$PATH" bash -c 'eval "$(my init bash)" || exit
    COMP_WORDS=(my "$@")
    COMP_CWORD=$#
    read -r -a spec <<<"$(complete -p my)"
    "${spec[-2]}" my "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}"' \
    bash "$@"
}

@test "Tab completes the full command names after my" {
  run -0 complete_my ""
  diff -u <(printf '%s\n' branch branch_history command_history config copy csv directory_history docker doctor env file_history go grep help init ip md open path port proxy replace repository_history vim worktree) <(sort <<<"$output")
  run -0 complete_my co
  [[ $output == $'command_history\nconfig\ncopy' ]]
  run -0 complete_my init ""
  [[ $output == bash ]]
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
command_history,ch clean copy delete edit list pick
config,c edit
csv view
directory_history,dh cd clean copy delete edit list
docker,d cd logs open shell
file_history,fh clean copy delete edit list open
repository_history,rh cd copy list
branch,b,br clean clean-remote default list switch
worktree,w,wt clean list pick pr purge remove
branch_history,bh copy list switch
port,p,pt cd find info kill list open pick
ip global local
EOF
  run -0 complete_my ch cl
  [[ $output == clean ]]
  run -0 complete_my ip g
  [[ $output == global ]]
  run -0 complete_my pt pick ""
  [[ $output == $'info\nopen\ncd' ]]
}

@test "Tab completes branch clean flags and other local branches for switch" {
  run -0 complete_my branch clean --w
  [[ $output == --weeks ]]
  run -0 complete_my br clean --y
  [[ $output == --yes ]]
  run -0 complete_my br clean-remote --y
  [[ $output == --yes ]]

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  cd -- "$BATS_TEST_TMPDIR"
  git init -q -b main
  git -c user.name=test -c user.email=test@example.com commit -qm first --allow-empty
  git branch feat/login
  git branch fix
  run -0 complete_my b switch fe
  [[ $output == feat/login ]]
  run -0 complete_my br switch fe
  [[ $output == feat/login ]]
  run -0 complete_my branch switch ""
  [[ $output == $'feat/login\nfix' ]]
  run -0 complete_my branch switch fix ""
  [[ -z $output ]]
  git branch 'topic/R&D'
  run -0 complete_my branch switch topic/
  [[ $output == 'topic/R\&D' ]]
  run -0 complete_my branch switch 'topic/R\&'
  [[ $output == 'topic/R\&D' ]]
}

@test "Tab offers nothing for unknown words and free text" {
  local line
  local -a words
  for line in other 'other ' 'ch other' 'ch list ' 'ch copy git ' 'pt kill ' 'pt pick cd ' 'ip local ' 'env ' 'go '; do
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
