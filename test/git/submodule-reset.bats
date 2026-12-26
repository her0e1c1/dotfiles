#!/usr/bin/env bats

# Test git_submodule_reset in a throwaway repository. It discards local changes, so it must not
# discard them and then leave the submodule on another commit.

setup() {
  tmp=$BATS_TEST_TMPDIR

  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  # Git refuses to clone a submodule from a local path by default.
  export GIT_ALLOW_PROTOCOL=file
  mkdir "$HOME"

  # main records sub at v2, and sub records its own submodule inner at v2.
  new_repo inner
  commit_file v1
  commit_file v2
  new_repo sub
  git submodule --quiet add "$tmp/inner" inner
  commit_file v1
  commit_file v2
  new_repo main
  git submodule --quiet add "$tmp/sub" sub
  git commit -q -m "add sub"
  git submodule --quiet update --init --recursive
}

new_repo() {
  git init -q -b master "$tmp/$1"
  cd -- "$tmp/$1" || return
}

commit_file() {
  echo "$1" >file
  git add .
  git commit -q -m "$1"
}

# Changes a tracked file and stages a new one in both submodules.
change_submodules() {
  local dir
  for dir in sub sub/inner; do
    echo local >"$dir/file"
    echo local >"$dir/staged"
    git -C "$dir" add staged
  done
}

# /bin/bash is Bash 3.2 on macOS, while bats runs in the first bash on PATH.
submodule_reset() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; git_submodule_reset' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/profile"
}

# git status in main also reports another commit or a change in sub and in sub/inner.
expect_clean() {
  diff -u -L "expected" -L "actual" \
    <(printf '%s\n' "status:" "sub v2" "inner v2") \
    <(echo "status:$(git status --short)" && echo "sub $(<sub/file)" && echo "inner $(<sub/inner/file)")
}

@test "a changed submodule on another commit returns to the recorded commit in one run" {
  git -C sub checkout -q HEAD~
  git -C sub/inner checkout -q HEAD~
  change_submodules

  submodule_reset
  expect_clean
}

@test "a changed submodule on the recorded commit loses the changes" {
  change_submodules

  submodule_reset
  expect_clean
}

@test "a submodule that sets another update mode is reset too" {
  local mode
  for mode in merge rebase none; do
    git config submodule.sub.update "$mode"
    change_submodules

    submodule_reset
    expect_clean
  done
}

@test "a failed update makes the function fail" {
  # No repository has this commit.
  git update-index --cacheinfo "160000,$(printf '1%.0s' {1..40}),sub"

  run submodule_reset
  echo "$output"
  [[ "$status" -ne 0 ]]
}
