#!/usr/bin/env bats

# Press dw in Tig's refs view in a throwaway repository. A wrong match force-removes a worktree with
# its uncommitted work, and the key asks nothing.

setup() {
  # Git prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  # Ignore the user's Git and Tig settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export TIGRC_SYSTEM='' TIGRC_USER="$BATS_TEST_DIRNAME/../../home/.tigrc"
  mkdir "$HOME" "$tmp/parent dir"

  git init -q -b master "$tmp/parent dir/main"
  cd -- "$tmp/parent dir/main" || return
  git commit -q --allow-empty -m first
  git worktree add -q -b spaced "$tmp/parent dir/copy me"
  # The paths under "parent dir" become this one when they are cut at the space.
  git worktree add -q -b cut "$tmp/parent"
  # Git lists this path, which has [topic] in it, before the worktree of the branch topic.
  git worktree add -q -b brackets "$tmp/a[topic]"
  git worktree add -q -b topic "$tmp/b"
  git branch no-worktree
  git tag tagged
  git update-ref refs/remotes/origin/topic master
  local dir
  for dir in "parent dir/copy me" parent "a[topic]" b; do
    touch "$tmp/$dir/untracked"
  done
}

# Selects the ref $1 in the refs view and presses dw. Tig reads the keys from TIG_SCRIPT, but it needs
# a terminal, which tmux gives it on a server of its own.
press_dw_on() {
  local tmux=(tmux -S "$tmp/tmux" -f /dev/null) i
  printf '%s\n' ":/$1\$" dw :quit >"$tmp/keys"
  env -u TMUX TIG_SCRIPT="$tmp/keys" "${tmux[@]}" new-session -d -x 100 -y 30 \
    "tig refs && touch '$tmp/quit'"
  for ((i = 0; i < 100; i++)); do
    "${tmux[@]}" has-session 2>/dev/null || break
    sleep 0.1
  done
  "${tmux[@]}" capture-pane -p 2>/dev/null && "${tmux[@]}" kill-server
  # The file is missing when Tig hangs or rejects a key. Fail then, because dw may not have run.
  rm "$tmp/quit"
}

# Compares the branches and the untracked files with $1 and $2.
expect_left() {
  diff -u -L "expected" -L "actual" \
    <(printf '%s\n' "$1" "$2") \
    <(
      git for-each-ref --format='%(refname:lstrip=2)' refs/heads/ | xargs
      cd -- "$tmp" && find . -name untracked | LC_ALL=C sort | sed 's|^\./||; s|/untracked$||' | paste -sd, -
    )
}

@test "dw removes the selected branch and its worktree when the path has a space" {
  press_dw_on spaced
  expect_left "brackets cut master no-worktree topic" "a[topic],b,parent"
}

@test "dw ignores another worktree with the branch name in its path" {
  press_dw_on topic
  expect_left "brackets cut master no-worktree spaced" "a[topic],parent dir/copy me,parent"
}

@test "dw changes nothing on a ref that has no linked worktree" {
  local ref
  # Tig gives "topic" as the branch name of origin/topic. The main worktree has master.
  for ref in no-worktree origin/topic tagged master; do
    echo "ref: $ref"
    press_dw_on "$ref"
    expect_left "brackets cut master no-worktree spaced topic" \
      "a[topic],b,parent dir/copy me,parent"
  done
}
