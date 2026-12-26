#!/usr/bin/env bats

# Run the real doctor.sh in a temporary home whose ~/dotfiles is a clone, with no step that can report
# a problem of its own. mise run sync pulls the branch that ~/dotfiles is on.

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  # The target macos needs macOS, and doctor.sh has no check for its macos step.
  export OSTYPE=darwin

  local seed="$BATS_TEST_TMPDIR/seed"
  mkdir -p "$HOME" "$seed/home"
  touch "$seed/home/file"
  cp -R -- "$BATS_TEST_DIRNAME/../../scripts" "$seed/scripts"
  printf '[macos]\n%s = ["macos"]\n%s = ["macos"]\n%s = ["macos"]\n' install sync system \
    >"$seed/scripts/targets.toml"
  # The default branch is not always called master.
  git init -q -b trunk "$seed"
  git -C "$seed" add .
  git -C "$seed" commit -q -m first
  dotfiles="$HOME/dotfiles"
  git clone -q "$seed" "$dotfiles"
}

doctor() {
  /bin/bash "$dotfiles/scripts/doctor.sh" macos
}

@test "doctor accepts a clean checkout on the default branch" {
  doctor
}

@test "doctor reports a checkout on another branch, and --fix does not switch it" {
  git -C "$dotfiles" switch -q -c work
  run doctor
  [[ $status -ne 0 && $output == *work*"git -C ~/dotfiles switch trunk"* ]]
  run /bin/bash "$dotfiles/scripts/doctor.sh" macos --fix
  [[ $status -ne 0 && $output == *work*"git -C ~/dotfiles switch trunk"* ]]
  [[ $(git -C "$dotfiles" branch --show-current) == work ]]
}

@test "doctor reports a detached HEAD" {
  git -C "$dotfiles" switch -q --detach
  run doctor
  [[ $status -ne 0 && $output == *"git -C ~/dotfiles switch trunk"* ]]
}

@test "doctor reports a checkout whose default branch is unknown" {
  git -C "$dotfiles" remote set-head origin --delete
  run doctor
  [[ $status -ne 0 && $output == *"git -C ~/dotfiles remote set-head origin --auto"* ]]
}
