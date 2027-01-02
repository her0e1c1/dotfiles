#!/usr/bin/env bats

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_NOSYSTEM=1
  export GIT_CONFIG_GLOBAL="$BATS_TEST_DIRNAME/../../home/.gitconfig"
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  git init -q -b master "$BATS_TEST_TMPDIR/work"
  cd "$BATS_TEST_TMPDIR/work" || return
  mkdir sub
  echo base >top
  echo base >sub/file
  git add .
  git commit -q -m init
}

commit_line() {
  echo "$1" >top
  git commit -q -a -m "$1"
}

@test "git a stages only the given file" {
  echo change >top
  echo change >sub/file
  git a top

  [[ $(git diff --cached --name-only) == top ]]
}

@test "git aa stages additions, edits and deletions across the worktree from a subdirectory" {
  echo new >added
  rm top
  cd sub
  echo change >file

  git aa

  [[ $(git diff --cached --name-status --no-renames) == $'A\tadded\nM\tsub/file\nD\ttop' ]]
}

@test "git d takes options and shows changes outside the current directory" {
  echo change >top
  cd sub

  [[ $(git d --name-only) == top ]]
}

@test "git st shows changes outside the current directory" {
  echo change >top
  cd sub

  [[ $(git st --short) == ' M ../top' ]]
}

@test "a conflict shows the base and its resolution is reused" {
  git switch -q -c topic
  commit_line topic
  git switch -q master
  commit_line master

  run git merge topic
  [[ $status -ne 0 ]]
  grep -q '^|||||||' top
  echo resolved >top
  git commit -q -a -m merge
  git reset -q --hard HEAD~

  run git merge topic
  [[ $status -ne 0 ]]
  [[ $(<top) == resolved ]]
}

@test "git rb squashes fixup commits and keeps uncommitted changes" {
  commit_line one
  echo two >top
  git add top
  git cf HEAD -q
  echo dirty >sub/file

  GIT_SEQUENCE_EDITOR=true git rb -q -i HEAD~2

  [[ $(git log --format=%s) == $'one\ninit' ]]
  [[ $(<top) == two ]]
  [[ $(<sub/file) == dirty ]]
}

@test "git b lists recently committed branches first" {
  GIT_COMMITTER_DATE='2030-01-01T00:00:00Z' git commit -q --allow-empty -m old
  git branch a-old
  GIT_COMMITTER_DATE='2031-01-01T00:00:00Z' git commit -q --allow-empty -m new
  git branch z-new
  git reset -q --hard HEAD~2

  [[ $(git b --format='%(refname:short)') == $'z-new\na-old\nmaster' ]]
}

@test "git dc shows only staged changes" {
  echo change >top
  echo change >sub/file
  git add top

  [[ $(git dc --name-only) == top ]]
}

@test "git g follows the current branch and git gb shows every local branch" {
  git switch -q -c topic
  commit_line topic
  git switch -q master
  commit_line master

  [[ $(git g --format=%s) != *topic* ]]
  [[ $(git gb --format=%s) == *topic* ]]
  [[ $(git g) == "* $(git rev-parse --short HEAD) master"* ]]
}

@test "git rb moves the branches stacked below the current one" {
  git switch -q -c lower
  commit_line lower
  git switch -q -c upper
  git commit -q --allow-empty -m upper
  git switch -q master
  git commit -q --allow-empty -m master
  git switch -q upper

  git rb -q master

  [[ $(git rev-parse lower) == $(git rev-parse upper~) ]]
  [[ $(git rev-parse lower~) == $(git rev-parse master) ]]
}

@test "git br shows the upstream of local branches without listing remote ones" {
  git update-ref refs/remotes/origin/master HEAD
  git config remote.origin.url .
  git config remote.origin.fetch '+refs/heads/*:refs/remotes/origin/*'
  git branch -q --set-upstream-to=origin/master

  run git br
  [[ $output == *'[origin/master]'* ]]
  [[ $output != *remotes/* ]]
}

@test "git lo, gd and ga compare the current branch with the remote" {
  git update-ref refs/remotes/origin/master HEAD
  git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/master
  git switch -q -c topic
  commit_line topic
  git switch -q --detach master
  commit_line remote
  git update-ref refs/remotes/origin/master HEAD
  git switch -q topic

  [[ $(git lo --format=%s) == topic ]]
  run git gd --format='%m%s'
  [[ $output == *'<remote'* && $output == *'>topic'* && $output == *'-init'* ]]
  [[ $(git ga --format=%s) == *remote* ]]
  [[ $(git gb --format=%s) != *remote* ]]
}

@test "git lt lists the changed files of each commit" {
  commit_line one

  [[ $(git lt -n 1) == *one*'top |'* ]]
}

@test "git z, zl and zp stash, list and restore changes" {
  echo change >top

  git z -q
  [[ $(<top) == base ]]
  [[ $(git zl) == 'stash@{0}:'* ]]

  git zp -q
  [[ $(<top) == change ]]
  [[ -z $(git zl) ]]
}

@test "git zu also stashes untracked files" {
  echo new >untracked

  git zu -q
  [[ ! -e untracked ]]

  git zp -q
  [[ $(<untracked) == new ]]
}

@test "git do shows only what the current branch commits" {
  git switch -q -c topic
  commit_line topic
  git switch -q master
  echo remote >sub/file
  git commit -q -a -m remote
  git update-ref refs/remotes/origin/master HEAD
  git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/master
  git switch -q topic
  echo dirty >sub/file

  [[ $(git 'do' --name-only) == top ]]
}

@test "git dh shows staged and unstaged changes and git ds counts lines" {
  echo change >top
  echo change >sub/file
  git add top

  [[ $(git dh --name-only) == $'sub/file\ntop' ]]
  [[ $(git ds) == *'sub/file |'*'1 file changed'* ]]
}

@test "git dw marks only the changed word" {
  commit_line 'keep old'
  echo 'keep new' >top

  run git dw
  [[ $output == *'keep '*old*new* ]]
  [[ $output != *'+keep'* ]]
}

@test "git ap stages a selected change and git u keeps it in the working tree" {
  echo change >top
  git ap top <<<y
  [[ $(git dc --name-only) == top ]]

  git u top
  git diff --cached --quiet
  [[ $(<top) == change ]]
}

@test "git cn amends the previous commit without changing its message" {
  echo change >top
  git a top
  git cn -q

  [[ $(git log --format=%s) == init ]]
  [[ $(git show HEAD:top) == change ]]
}

@test "git du and lu compare committed work with the upstream fork point" {
  git switch -q -c topic --track master
  commit_line local
  git switch -q master
  echo remote >sub/file
  git commit -q -a -m remote
  git switch -q topic
  echo dirty >sub/file

  [[ $(git du --name-only) == top ]]
  [[ $(git lu --format=%s) == local ]]
}

@test "git zs includes untracked files and status reports the stash" {
  echo new >untracked
  git zu -q

  [[ $(git zs) == *'+new'* ]]
  [[ $(git status --porcelain=v2) == '# stash 1' ]]
}

@test "interactive rebase rejects a silently removed commit" {
  commit_line one
  echo two >sub/file
  git commit -q -a -m two

  run env LC_ALL=C GIT_SEQUENCE_EDITOR="sed -i.bak '1d'" git rb -i HEAD~2
  [[ $status -ne 0 ]]
  [[ $output == *'commits may have been dropped'* ]]
  git rba
  [[ $(git log --format=%s) == $'two\none\ninit' ]]
}

@test "tags sort by version" {
  git tag v1.10
  git tag v1.9
  [[ $(git tag) == $'v1.9\nv1.10' ]]
}
