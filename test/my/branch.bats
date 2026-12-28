#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"
  export PATH="$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  eval "$(my init bash)"
  cdls() { cd -- "$1" || return; }

  git init -q -b trunk "$tmp/main"
  cdls "$tmp/main"
  GIT_COMMITTER_DATE=2024-01-01T00:00:00Z git commit -qm first --allow-empty
  git remote add origin "$tmp/offline"
  git update-ref refs/remotes/origin/trunk HEAD
  git remote set-head origin trunk
}

@test "branch list shows every local branch by latest commit with tracking and checkout details" {
  git branch alpha
  git branch --set-upstream-to=origin/trunk
  GIT_COMMITTER_DATE=2024-01-02T00:00:00Z git commit -qm second --allow-empty
  run -0 my branch list
  [[ ${#lines[@]} == 2 ]]
  [[ ${lines[0]} == *"* trunk"* && ${lines[0]} == *2024-01-02* ]]
  [[ ${lines[0]} == *origin/trunk*"ahead 1"* && ${lines[0]} == *"$tmp/main"* ]]
  [[ ${lines[1]} == *alpha* && ${lines[1]} == *2024-01-01* ]]
  local listing=$output
  run -0 my b list
  [[ $output == "$listing" ]]
  run -0 my br list
  [[ $output == "$listing" ]]
}

@test "branch cd requires an exact local name and never creates a tracking branch" {
  git worktree add -qb feat/linked "$tmp/linked"
  git branch topic
  git update-ref refs/remotes/origin/remote-only HEAD
  run -2 my branch switch topic
  run ! my branch cd feat
  run ! my branch cd remote-only
  [[ $(git branch --show-current) == trunk ]]
  run -1 git show-ref --verify --quiet refs/heads/remote-only
  my branch cd topic
  [[ $(git branch --show-current) == topic ]]
}

fake_fzf() {
  export PATH="$HOME:$PATH"
  cat >"$HOME/fzf" <<'SH'
#!/bin/bash
cat >candidates
[[ -e selection ]] || exit 130
cat selection
SH
  chmod +x "$HOME/fzf"
}

@test "branch with a name switches to it or enters its worktree, and an unknown name changes nothing" {
  git worktree add -qb linked "$tmp/side tree"
  git branch topic
  git branch list
  git update-ref refs/remotes/origin/remote-only HEAD
  local name
  for name in b br branch; do
    my "$name" topic
    [[ $(git branch --show-current) == topic ]]
    my "$name" -- list
    [[ $(git branch --show-current) == list ]]
    my "$name" linked
    [[ $PWD == "$tmp/side tree" ]]
    cdls "$tmp/main"
  done
  local missing
  for missing in delete top remote-only; do
    run -1 my b "$missing"
    [[ $output == *"no local branch named \"$missing\""* ]]
  done
  run -2 my b topic extra
  [[ $(git branch --show-current) == list ]]
  run -1 git show-ref --verify --quiet refs/heads/remote-only
}

@test "branch without a name picks another branch in fzf, and cancelling changes nothing" {
  git branch topic
  fake_fzf
  local name
  for name in b br branch; do
    run -130 my "$name"
    [[ -z $output && $(git branch --show-current) == trunk ]]
    [[ $(tr '\0' '\n' <candidates) == topic ]]
    printf 'topic\0' >selection
    my "$name"
    [[ $(git branch --show-current) == topic ]]
    rm selection
    git switch -q trunk
  done
}

@test "branch cd offers unvisited branches in fzf and excludes the current branch" {
  git branch unused
  fake_fzf
  run -130 my branch cd
  [[ $(git branch --show-current) == trunk ]]
  [[ $(tr '\0' '\n' <candidates) == unused ]]
  printf 'unused\0' >selection
  my branch cd
  [[ $(git branch --show-current) == unused ]]
}

@test "branch cd and default enter existing worktrees without switching either checkout" {
  git worktree add -qb linked "$tmp/side tree"
  my branch cd linked
  [[ $PWD == "$tmp/side tree" && $(git branch --show-current) == linked ]]
  my branch default
  [[ $PWD == "$tmp/main" && $(git branch --show-current) == trunk ]]
  [[ $(git -C "$tmp/side tree" branch --show-current) == linked ]]
}

@test "branch default follows origin HEAD and refuses to guess or create a missing branch" {
  git switch -qc main
  git remote set-head origin --delete
  run ! my branch default
  [[ $(git branch --show-current) == main ]]
  git remote set-head origin trunk
  my branch default
  [[ $(git branch --show-current) == trunk ]]
  git switch -q main
  git branch -d trunk
  run ! my branch default
  [[ $(git branch --show-current) == main ]]
  run -1 git show-ref --verify --quiet refs/heads/trunk
}
