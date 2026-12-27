#!/usr/bin/env bats

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_NOSYSTEM=1
  export GIT_CONFIG_GLOBAL="$BATS_TEST_TMPDIR/gitconfig"
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export MISE_TRUSTED_CONFIG_PATHS="$HOME/repo"
  remotes="$BATS_TEST_TMPDIR/remotes"
  mkdir -p "$HOME/dotfiles" "$remotes"
  git config --global url."$remotes/".insteadOf https://github.com/
  git config --global init.defaultBranch main
  repositories=()
}

remote() {
  local work="$BATS_TEST_TMPDIR/work/$1"
  git init -q "$work"
  printf '%s\n' "$2" >"$work/mise.toml"
  git -C "$work" add mise.toml
  git -C "$work" commit -q -m first
  git clone -q --bare "$work" "$remotes/$1.git"
  repositories+=("$1")
}

sync() {
  local IFS=,
  echo "REPOSITORIES=${repositories[*]}" >"$HOME/dotfiles/.env"
  run bash -c '
    DOTFILES_DIR=~/dotfiles
    source "$1/common.sh"
    source "$1/env.sh"
    source "$1/repositories.sh"
    sync_repositories
  ' _ "$BATS_TEST_DIRNAME/../../scripts/lib"
}

@test "sync runs each clone's sync task" {
  remote owner/a '[tasks.sync]
run = "touch synced"'
  sync
  [[ "$status" -eq 0 ]]
  [[ -e "$HOME/repo/a/synced" ]]
}

@test "sync skips a clone without a sync task" {
  remote owner/a '[tasks.other]
run = "touch other"'
  sync
  [[ "$status" -eq 0 ]]
  [[ "$output" != *"Running mise run sync"* ]]
}

@test "sync reports a clone whose mise config cannot be read and still syncs the rest" {
  remote owner/broken '[tasks.sync'
  remote owner/good '[tasks.sync]
run = "touch synced"'
  sync
  [[ "$status" -eq 1 ]]
  [[ "$output" == *"Could not read the mise tasks in $HOME/repo/broken"* ]]
  [[ "$output" == *"Failed to sync: owner/broken"* ]]
  [[ -e "$HOME/repo/good/synced" ]]
}
