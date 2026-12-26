#!/usr/bin/env bats

setup() {
  tmp=$BATS_TEST_TMPDIR
  profile=$BATS_TEST_DIRNAME/../../home/.config/shell/profile

  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  git init -q --bare -b master "$tmp/origin.git"
  git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  git commit -q --allow-empty -m first
  local old new branch
  old=$(git rev-parse HEAD)
  git push -q origin master
  for branch in closed merged bot by-someone develop fork-name in-use-base in-use-head no-pr \
    past-base protected pushed-later pushed-meanwhile; do
    git push -q origin "master:refs/heads/$branch"
  done
  git push -q origin master:refs/tags/merged
  git commit -q --allow-empty -m second
  new=$(git rev-parse HEAD)
  git push -q origin master:pushed-later

  export PULL_REQUESTS="$tmp/pull-requests.json" NEW_COMMIT="$new" ORIGIN="$tmp/origin.git"
  export CAN_ADMINISTER=true
  jq -Rn '[inputs | split(" ") | {number: input_line_number, state: .[0], author: {login: .[1],
    is_bot: (.[1] | startswith("app/"))}, headRepository: {nameWithOwner: .[2]},
    headRefName: .[3], baseRefName: .[4], headRefOid: .[5]}]' >"$PULL_REQUESTS" <<LIST
MERGED me me/app pushed-meanwhile master $old
CLOSED me me/app closed master $old
MERGED me me/app merged master $old
CLOSED me me/app merged master $old
MERGED app/dependabot me/app bot master $old
MERGED someone me/app by-someone master $old
MERGED me me/app develop master $old
CLOSED me someone/app fork-name master $old
CLOSED me me/app in-use-base master $old
OPEN me me/app stacked in-use-base $old
CLOSED me me/app in-use-head master $old
OPEN me me/app in-use-head master $old
MERGED me me/app past-base master $old
MERGED me me/app deleted past-base $old
MERGED me me/app protected master $old
MERGED me me/app pushed-later master $old
LIST

  cat >"$tmp/stubs.sh" <<'STUBS'
gh() (
  set -o pipefail
  fields='' filter='' state='' command="$1 $2" arguments="$*"
  while [[ $# -gt 0 ]]; do
    case "$1" in
    --state) state=$2 ;;
    --json) fields=$2 ;;
    --jq) filter=$2 ;;
    *) ;;
    esac
    shift
  done
  case "$command" in
  "repo view")
    jq -n '{nameWithOwner: "me/app", defaultBranchRef: {name: "master"},
      viewerCanAdminister: env.CAN_ADMINISTER | fromjson}'
    ;;
  "pr list")
    jq --arg state "$state" --arg fields "$fields" '[.[]
      | select((.state == "OPEN") == ($state == "open"))
      | with_entries(select(.key | IN($fields | split(",")[])))]' "$PULL_REQUESTS"
    ;;
  "api user") echo '{"login": "me"}' ;;
  "api --paginate")
    [[ "$arguments" == *"repos/me/app/branches?protected=true"* ]] || return
    echo '[{"name": "protected"}]'
    ;;
  *) return 1 ;;
  esac | jq -r "$filter"
)
STUBS
}

# Runs the function in the clone. /bin/bash is Bash 3.2 on macOS, while bats runs in the first bash
# on PATH.
delete_remote_closed_branches() {
  # shellcheck disable=SC2016
  BASH_ENV="$tmp/stubs.sh" /bin/bash -c '
    git() {
      command git "$@" || return
      [[ "$1" != ls-remote ]] ||
        command git -C "$ORIGIN" update-ref refs/heads/pushed-meanwhile "$NEW_COMMIT"
    }
    . "$0" >/dev/null
    git_delete_remote_closed_branches "$@"
  ' "$profile" "$@"
}

expect_branches() {
  diff -u -L "expected" -L "actual" <(printf '%s\n' "$@") \
    <(git -C "$ORIGIN" for-each-ref --format='%(refname:lstrip=2)' refs/heads/)
}

kept=(by-someone develop fork-name in-use-base in-use-head master no-pr past-base protected
  pushed-later pushed-meanwhile)

@test "-y deletes finished branches, keeps the rest, and fails for the one pushed to meanwhile" {
  run delete_remote_closed_branches -y
  echo "$output"
  [[ "$status" -eq 1 ]] || return 1
  expect_branches "${kept[@]}"
  grep -Fx "Deleting remote branch 'origin/merged' of merged PR #3" <<<"$output"
  grep -F "failed to delete 'origin/pushed-meanwhile'" <<<"$output"
  [[ "$(grep -c '^Deleting ' <<<"$output")" -eq 4 ]]
}

@test "the answer y to every question deletes the same branches" {
  yes | delete_remote_closed_branches || true
  expect_branches "${kept[@]}"
}

@test "the answer n keeps every branch" {
  yes n | delete_remote_closed_branches
  expect_branches bot by-someone closed develop fork-name in-use-base in-use-head master merged \
    no-pr past-base protected pushed-later pushed-meanwhile
}

@test "bot branches stay in a repository that the user does not administer" {
  CAN_ADMINISTER=false delete_remote_closed_branches -y || true
  expect_branches bot "${kept[@]}"
}

@test "a second run finds nothing and succeeds" {
  delete_remote_closed_branches -y || true
  [[ "$(delete_remote_closed_branches -y)" == "No remote branches matched." ]]
}

@test "a failed pull request lookup deletes nothing" {
  echo 'not JSON' >"$PULL_REQUESTS"
  run delete_remote_closed_branches -y
  [[ "$status" -ne 0 ]] || return 1
  git -C "$ORIGIN" rev-parse --verify refs/heads/closed
}

@test "mise run clean deletes the finished branches of each clone" {
  git init -q --bare -b master "$tmp/dotfiles.git"
  git push -q "$tmp/dotfiles.git" master
  git clone -q "$tmp/dotfiles.git" "$HOME/dotfiles"
  mkdir -p "$HOME/dotfiles/home/.config/shell" "$HOME/dotfiles/my"
  cp "$profile" "$HOME/dotfiles/home/.config/shell/profile"
  cp "$BATS_TEST_DIRNAME/../../my/my.sh" "$HOME/dotfiles/my/my.sh"
  cp -R "$BATS_TEST_DIRNAME/../../scripts" "$HOME/dotfiles/scripts"
  echo 'REPOSITORIES=me/app' >"$HOME/dotfiles/.env"
  git clone -q "$ORIGIN" "$HOME/repo/app"
  git -C "$HOME/repo/app" remote set-url origin https://github.com/me/app.git
  git -C "$HOME/repo/app" config "url.$ORIGIN.insteadOf" https://github.com/me/app.git

  BASH_ENV="$tmp/stubs.sh" "$HOME/dotfiles/scripts/clean-repositories.sh"
  expect_branches by-someone develop fork-name in-use-base in-use-head master no-pr past-base \
    protected pushed-later
}
