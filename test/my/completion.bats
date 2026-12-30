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
  diff -u <(printf '%s\n' branch copy csv docker doctor env go grep help history init ip md open path port proxy replace snippet tmux traefik url vim worktree) <(sort <<<"$output")
  run -0 complete_my co
  [[ $output == copy ]]
  run -0 complete_my init ""
  [[ $output == bash ]]
  run -0 complete_my h
  [[ $output == $'help\nhistory' ]]
}

@test "Tab completes the five history types and the same actions after each shortcut" {
  local kind shortcut actions
  run -0 complete_my history ""
  [[ $output == $'branch\ncommand\ndirectory\nfile\npurge\nrepository' ]]
  while read -r kind shortcut actions; do
    run -0 complete_my history "$kind" ""
    [[ $(sort <<<"$output" | xargs) == "$actions" ]]
    run -0 complete_my "$shortcut" ""
    [[ $(sort <<<"$output" | xargs) == "$actions" ]]
  done <<'EOF'
command hc clean copy edit list pick purge rm
directory hd cd clean copy edit list purge rm
file hf clean copy edit list open purge rm
repository hr cd copy list
branch hb cd copy list
EOF
  run -0 complete_my hc cl
  [[ $output == clean ]]
  run -0 complete_my history directory list --r
  [[ $output == --repo ]]
}

@test "Tab offers the same actions for a command and its alias" {
  local name actions names
  while read -r names actions; do
    for name in ${names//,/ }; do
      run -0 complete_my "$name" ""
      [[ $(sort <<<"$output" | xargs) == "$actions" ]]
    done
  done <<'EOF'
history,h branch command directory file purge repository
snippet,s edit new rm
docker,d cd clean copy exec info list logs open purge restart rm shell stop usage
traefik add copy docker doctor list logs open rm run start status stop
branch,b,br cd default list purge
worktree,w,wt cd clean list pr purge rm
port,p,pt cd find info kill list open
tmux,t add go list purge restore rm
ip global local
EOF
  run -0 complete_my ip g
  [[ $output == global ]]
  run -0 complete_my ip --j
  [[ $output == --json ]]
  run -0 complete_my t go --her
  [[ $output == --here ]]
  run -0 complete_my t --els
  [[ $output == --elsewhere ]]
  run -0 complete_my t go --elsewhere --wor
  [[ $output == --worktree ]]
  run -0 complete_my t --pan
  [[ $output == --panes ]]
  run -0 complete_my t go --pan
  [[ $output == --panes ]]
  run -0 complete_my t list --pan
  [[ $output == --panes ]]
}

@test "Tab completes branch purge flags and other local branches for cd" {
  run -0 complete_my branch purge --w
  [[ $output == --weeks ]]
  run -0 complete_my br purge --y
  [[ $output == --yes ]]
  run -0 complete_my br purge --r
  [[ $output == --remote ]]

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  cd -- "$BATS_TEST_TMPDIR"
  git init -q -b main
  git -c user.name=test -c user.email=test@example.com commit -qm first --allow-empty
  git branch feat/login
  git branch fix
  run -0 complete_my b cd fe
  [[ $output == feat/login ]]
  run -0 complete_my br cd fe
  [[ $output == feat/login ]]
  run -0 complete_my b fe
  [[ -z $output ]]
  run -0 complete_my branch cd ""
  [[ $output == $'feat/login\nfix' ]]
  run -0 complete_my branch cd fix ""
  [[ -z $output ]]
  git branch 'topic/R&D'
  run -0 complete_my branch cd topic/
  [[ $output == 'topic/R\&D' ]]
  run -0 complete_my branch cd 'topic/R\&'
  [[ $output == 'topic/R\&D' ]]
}

@test "Tab offers nothing for unknown words and free text" {
  local line
  local -a words
  for line in other 'other ' 'hc other' 'hc list ' 'hc copy git ' 'pt kill ' 'pt cd ' 'ip local ' 'env ' 'go '; do
    IFS=' ' read -r -a words <<<"$line."
    words[-1]=${words[-1]%.}
    run -0 complete_my "${words[@]}"
    [[ -z $output ]]
  done
}

@test "Tab completes the flags of a history action after a hyphen, but not after --" {
  local name
  for name in hc hd hf; do
    run -0 complete_my "$name" rm git show --a
    [[ $output == --all ]]
    run -0 complete_my "$name" rm --a
    [[ $output == --all ]]
  done
  run -0 complete_my hc rm -- git --a
  [[ -z $output ]]
  for name in list copy; do
    run -0 complete_my hb "$name" --a
    [[ $output == --all ]]
  done
  for name in 'hc list' 'hd list' 'hf list' 'hr list' 'hb list'; do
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
    run -0 complete_my hc rm "$word" --a
    [[ $output == --all ]]
  done
  [[ ! -e $BATS_TEST_TMPDIR/ran ]]
}
