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
  run -0 my b
  [[ $output == "$listing" ]]
  run -0 my br list
  [[ $output == "$listing" ]]
  run -0 my branch
  [[ $output == "$listing" ]]
}

@test "branch switch requires an exact local name and never creates a tracking branch" {
  git worktree add -qb feat/linked "$tmp/linked"
  git branch topic
  git update-ref refs/remotes/origin/remote-only HEAD
  run ! my branch switch feat
  run ! my branch switch remote-only
  [[ $(git branch --show-current) == trunk ]]
  run -1 git show-ref --verify --quiet refs/heads/remote-only
  my branch switch topic
  [[ $(git branch --show-current) == topic ]]
}

@test "branch switch offers unvisited branches in fzf and excludes the current branch" {
  git branch unused
  export PATH="$HOME:$PATH"
  cat >"$HOME/fzf" <<'SH'
#!/bin/bash
cat >candidates
[[ -e selection ]] || exit 130
cat selection
SH
  chmod +x "$HOME/fzf"
  run -130 my branch switch
  [[ $(git branch --show-current) == trunk ]]
  [[ $(tr '\0' '\n' <candidates) == unused ]]
  printf 'unused\0' >selection
  my branch switch
  [[ $(git branch --show-current) == unused ]]
}

@test "branch switch and default enter existing worktrees without switching either checkout" {
  git worktree add -qb linked "$tmp/side tree"
  my branch switch linked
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
