#!/usr/bin/env bats

setup() {
  tmp=$BATS_TEST_TMPDIR

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_NOSYSTEM=1
  export GIT_CONFIG_GLOBAL="$BATS_TEST_DIRNAME/../../home/.gitconfig"
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  git init -q --bare -b master "$tmp/remote.git"
  git clone -q "$tmp/remote.git" "$tmp/work" 2>/dev/null
  cd "$tmp/work" || return
  git commit -q --allow-empty -m init
  git push -q origin master
}

@test "git p on a new branch sets the upstream so git pull works" {
  git switch -q -c topic
  git commit -q --allow-empty -m topic
  git p -q

  [[ $(git rev-parse --abbrev-ref '@{upstream}') == origin/topic ]]
  git pull -q
}

@test "git f removes origin branches deleted on the remote" {
  git push -q origin master:feature
  git f -q
  git rev-parse -q --verify refs/remotes/origin/feature

  git --git-dir="$tmp/remote.git" branch -q -D feature
  git f -q

  run git rev-parse -q --verify refs/remotes/origin/feature
  [[ $status -ne 0 ]]
  git rev-parse -q --verify refs/heads/master
}

@test "git pf replaces a rewritten commit but not a commit it has not integrated" {
  git switch -q -c topic
  git commit -q --allow-empty -m topic
  git p -q
  git commit -q --amend --allow-empty -m rewritten
  git pf -q
  [[ $(git --git-dir="$tmp/remote.git" log -1 --format=%s topic) == rewritten ]]

  git clone -q -b topic "$tmp/remote.git" "$tmp/other"
  git -C "$tmp/other" commit -q --allow-empty -m other
  git -C "$tmp/other" push -q origin topic
  git f -q
  git commit -q --amend --allow-empty -m again

  run git pf -q
  [[ $status -ne 0 ]]
  [[ $(git --git-dir="$tmp/remote.git" log -1 --format=%s topic) == other ]]
}
