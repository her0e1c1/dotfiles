#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export PATH="$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  eval "$(my init bash)"

  main="$tmp/parent dir/main"
  mkdir -p "$main"
  git init -q -b master "$main"
  cd -- "$main" || return
  git commit -q --allow-empty -m first
}

wt() {
  my wt "$@"
}

branch() {
  git -C "$1" branch --show-current
}

@test "a new name makes a branch from HEAD, records its base and enters it" {
  wt topic
  [[ "$PWD" == "$main/.worktrees/topic" ]]
  [[ "$(branch .)" == topic ]]
  [[ "$(git config branch.topic.base)" == master ]]
}

@test "the standalone binary prints just the destination for new and existing worktrees" {
  run -0 --separate-stderr command my wt topic
  [[ $output == "$main/.worktrees/topic" ]]
  run -0 --separate-stderr command my wt topic
  [[ $output == "$main/.worktrees/topic" && $PWD == "$main" ]]
}

@test "a failed base write leaves the new worktree in place without entering it" {
  echo main >.env
  touch .git/config.lock
  local code=0
  wt -c topic || code=$?
  [[ $code != 0 && $PWD == "$main" ]]
  [[ $(branch .worktrees/topic) == topic ]]
  [[ $(<.worktrees/topic/.env) == main ]]
}

@test "the same name enters the worktree again" {
  wt topic
  cd -- "$main"
  wt topic
  [[ "$PWD" == "$main/.worktrees/topic" ]]
  [[ "$(git worktree list --porcelain | grep -c '^worktree ')" == 2 ]]
}

@test "a worktree made from a linked worktree goes under the main one" {
  wt parent
  git commit -q --allow-empty -m second
  wt child
  [[ "$PWD" == "$main/.worktrees/child" ]]
  [[ "$(git config branch.child.base)" == parent ]]
  [[ "$(git rev-parse HEAD)" == "$(git rev-parse parent)" ]]
}

@test "a name with a slash keeps the slash in the branch and creates private parent directories" {
  wt feat/topic
  [[ "$PWD" == "$main/.worktrees/feat/topic" ]]
  [[ "$(branch .)" == feat/topic ]]
  [[ $(ls -ld "$main/.worktrees") == drwx------* ]]
  [[ $(ls -ld "$main/.worktrees/feat") == drwx------* ]]
}

@test "an existing local branch is checked out and gets no base" {
  git branch old
  wt old
  [[ "$(branch .)" == old ]]
  run git config branch.old.base
  [[ "$status" == 1 ]]
}

@test "a branch that only origin has is tracked" {
  git remote add origin "$tmp/nowhere"
  git update-ref refs/remotes/origin/remote-only HEAD
  wt remote-only
  [[ "$(git rev-parse --abbrev-ref '@{upstream}')" == origin/remote-only ]]
}

@test "a detached HEAD records no base" {
  git checkout -q --detach
  wt topic
  run git config branch.topic.base
  [[ "$status" == 1 ]]
}

@test "-s adds three random characters to the directory and the branch" {
  wt -s topic
  [[ $PWD == "$main/.worktrees/topic-"??? ]]
  [[ "$(branch .)" == "${PWD##*/}" ]]
}

@test "-s releases the reserved directory when Git cannot create the branch" {
  git branch blocked
  run ! wt -s blocked/topic
  [[ -d .worktrees/blocked ]]
  run ! compgen -G '.worktrees/blocked/topic-???'
}

@test "-c copies the local settings of the current worktree, without overwriting" {
  echo main >.env
  wt parent
  echo parent >.env
  echo tools >mise.local.toml
  chmod 600 .env
  wt -c child
  [[ "$(cat .env)" == parent ]]
  [[ "$(cat mise.local.toml)" == tools ]]
  [[ $(ls -l .env) == -rw-------* ]]

  cd -- "$main"
  echo changed >.env
  wt -c child
  [[ "$(cat .env)" == parent ]]
}

@test "the local settings stay behind without -c" {
  echo main >.env
  wt topic
  [[ ! -e .env ]]
}

@test "-c keeps the new branch's base when a symlink loop prevents copying settings" {
  git switch -qc parent
  ln -s .env .env
  run -1 wt -c topic
  [[ $output == *"$main/.env"* ]]
  [[ -d .worktrees/topic && ! -e .worktrees/topic/.env ]]
  [[ "$(git config branch.topic.base)" == parent ]]
}

@test "a branch checked out elsewhere fails and leaves no directory" {
  run wt master
  [[ "$status" != 0 ]]
  [[ ! -e "$main/.worktrees/master" ]]
}

@test "outside a repository it fails and makes nothing" {
  mkdir "$tmp/plain"
  cd -- "$tmp/plain"
  export GIT_CEILING_DIRECTORIES="$tmp"
  run wt topic
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees ]]
}

@test "a wrong number of names or an unknown option makes nothing" {
  run wt
  [[ "$status" != 0 ]]
  run wt one two
  [[ "$status" != 0 ]]
  run wt -x one
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees ]]
}

@test "failed checkout preserves an existing empty directory" {
  mkdir -p .worktrees/master
  run wt master
  [[ "$status" != 0 ]]
  [[ -d .worktrees/master ]]
}

@test "invalid names cannot enter the main checkout or create parent directories" {
  mkdir .worktrees
  run wt ..
  [[ "$status" != 0 ]]
  run wt -s ../outside/topic
  [[ "$status" != 0 ]]
  [[ ! -e outside ]]
  run wt feat/bad..name
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees/feat ]]
}

@test "a symlink cannot redirect a worktree outside the worktree directory" {
  mkdir .worktrees "$tmp/elsewhere"
  ln -s "$tmp/elsewhere" .worktrees/feat
  run wt feat/topic
  [[ "$status" != 0 ]]
  [[ ! -e "$tmp/elsewhere/topic" ]]
}

mock_picker() {
  mkdir -p "$HOME" "$tmp/bin"
  export PATH="$tmp/bin:$PATH"
  cat >"$tmp/bin/fzf" <<'SCRIPT'
#!/usr/bin/env bash
while IFS= read -r -d '' row || [[ -n $row ]]; do
  printf '%s\n' "$row" >>"$HOME/choices"
  printf '%s\0' "$row"
done
if [[ -n ${change_path-} ]]; then touch "$change_path"; fi
SCRIPT
  chmod +x "$tmp/bin/fzf"
}

@test "list shows branches, paths, state and commits in worktree order, and -- escapes action names" {
  wt -- list
  touch local
  run -0 wt list
  [[ ${lines[0]} == *"master"*"$main"*first* ]]
  [[ ${lines[1]} == *"* list"*dirty*"$main/.worktrees/list"*first* ]]
}

@test "pick enters another worktree even when it has changes" {
  wt feat/topic
  touch local
  cd -- "$main"
  mock_picker
  wt pick
  [[ $PWD == "$main/.worktrees/feat/topic" ]]
}

@test "remove confirms, preserves branches and skips main, current, locked, dirty and ignored" {
  wt locked
  git worktree lock .
  wt dirty
  touch untracked
  wt ignored
  echo .env >>"$main/.git/info/exclude"
  touch .env
  wt detached
  git switch -q --detach
  wt target
  git commit -q --allow-empty -m unmerged
  wt current
  mock_picker
  wt remove <<<n
  [[ -d "$main/.worktrees/target" ]]
  [[ $(wc -l <"$HOME/choices") -eq 1 ]]
  wt remove <<<y
  [[ ! -d "$main/.worktrees/target" ]]
  git show-ref --verify --quiet refs/heads/target
}

@test "remove stops when it cannot print the selected worktree or confirmation" {
  wt topic
  cd -- "$main"
  mock_picker
  local code=0
  wt remove 2</dev/null <<<y || code=$?
  [[ $code == 1 && -d .worktrees/topic ]]
}

@test "clean selects multiple merged branches against main even from another worktree" {
  wt one
  wt two
  wt pending
  git commit -q --allow-empty -m pending
  wt current
  mock_picker
  wt clean <<<y
  [[ ! -d "$main/.worktrees/one" && ! -d "$main/.worktrees/two" ]]
  [[ -d "$main/.worktrees/pending" && -d "$PWD" ]]
}

@test "no eligible worktree is a successful no-op" {
  run -0 wt clean
  [[ $output == "No eligible worktrees." ]]
}

@test "remove rechecks ignored files created while choosing" {
  wt topic
  echo .env >>"$main/.git/info/exclude"
  export change_path="$PWD/.env"
  cd -- "$main"
  mock_picker
  run -1 wt remove <<<y
  [[ $output == *"worktree changed"* && -f $change_path ]]
}

@test "purge previews all targets and requires a single y or Y" {
  git worktree add -q -b topic "$tmp/dirty tree"
  touch "$tmp/dirty tree/untracked"
  git worktree add -q --detach "$tmp/detached"
  local answer
  for answer in '' n yes; do
    run -1 wt purge <<<"$answer"
    [[ $output == *"Secondary worktrees to purge:"*"$tmp/detached"*"$tmp/dirty tree"* ]]
    [[ $output == *"Purge these worktrees? [y/N]"*"Cancelled."* ]]
    [[ -f $tmp/dirty\ tree/untracked && -d $tmp/detached ]]
  done
  run -1 wt purge </dev/null
  run -2 wt purge extra <<<y
  run -0 my worktree purge <<<Y
  [[ ! -d $tmp/dirty\ tree && ! -d $tmp/detached ]]
  git show-ref --verify --quiet refs/heads/topic
  run -0 wt purge </dev/null
  [[ $output == "No secondary worktrees to purge." ]]
}

@test "purge keeps main, current through a symlink, locked, unavailable and containing worktrees" {
  git worktree add -q --detach "$tmp/link/current"
  mv "$tmp/link" "$tmp/real"
  ln -s real "$tmp/link"
  git worktree add -q --detach "$tmp/locked"
  git worktree lock "$tmp/locked"
  git worktree add -q --detach "$tmp/missing"
  mv "$tmp/missing" "$tmp/moved"
  git worktree add -q --detach "$tmp/outer"
  git worktree add -q --detach "$tmp/outer/inner"
  cd -- "$tmp/link/current"
  run -0 wt purge <<<y
  [[ $output == *"$tmp/outer/inner"* && $output != *"$tmp/locked"* && $output != *"$tmp/missing"* ]]
  [[ -d $main && -d $tmp/real/current && -d $tmp/locked && -d $tmp/outer && ! -d $tmp/outer/inner ]]
}

@test "purge stops if a worktree becomes locked after the initial listing" {
  git worktree add -q --detach "$tmp/target"
  mkdir "$tmp/bin"
  real_git=$(command -v git)
  export real_git target="$tmp/target"
  cat >"$tmp/bin/git" <<'SCRIPT'
#!/usr/bin/env bash
"$real_git" "$@" || exit
if [[ $1 == worktree && $2 == list && ! -e $target/locked ]]; then
  touch "$target/locked"
  "$real_git" worktree lock "$target"
fi
SCRIPT
  chmod +x "$tmp/bin/git"
  export PATH="$tmp/bin:$PATH"
  run -1 wt purge <<<y
  [[ $output == *"worktree changed"* && -d $target ]]
}
