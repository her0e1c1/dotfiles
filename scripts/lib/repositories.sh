# shellcheck shell=bash

# The GitHub repositories that REPOSITORIES in $ENV_FILE lists as owner/name, separated by commas.
# Each one lives in ~/repo/NAME. Shared by the repositories sync step, doctor.sh, clean.sh,
# clean-repositories.sh, and github.sh. Runs under macOS /bin/bash 3.2.

# Print the listed repositories, separated by whitespace.
repositories() {
  env_value REPOSITORIES | tr ',' ' '
}

repository_dir() {
  echo "$HOME/repo/${1#*/}"
}

# Succeed when DIR is a Git checkout whose origin is REPO on github.com.
# Usage: is_clone REPO DIR
is_clone() {
  [[ -e "$2/.git" && "$(git -C "$2" config --get remote.origin.url)" =~ [/@]github\.com[:/]"$1"(\.git)?$ ]]
}

# Succeed and name the operation when a merge, cherry-pick, revert or rebase is in progress in DIR.
# A stash there takes the resolved conflicts away from the operation: a continued rebase then drops
# the commit, and a merge loses its second parent. git stash pop does not bring those back.
# Usage: operation_in_progress DIR
operation_in_progress() {
  local entry path
  # A rebase comes first, because it can stop inside a merge or a cherry-pick of its own.
  for entry in rebase-merge:rebase rebase-apply:rebase MERGE_HEAD:merge \
    CHERRY_PICK_HEAD:cherry-pick REVERT_HEAD:revert; do
    path=$(git -C "$1" rev-parse --git-path "${entry%:*}") || return 1
    # Git prints the path relative to DIR, except in a linked worktree.
    [[ "$path" == /* ]] || path="$1/$path"
    if [[ -e "$path" ]]; then
      echo "Left $1 alone, because a ${entry#*:} is in progress. Finish or abort it first."
      return 0
    fi
  done
  return 1
}

# Clone REPO from github.com over HTTPS into DIR, with the GitHub CLI login as the credential helper.
# The clone keeps the helper, so later fetches of a private repository use it too.
# Usage: clone_repository REPO DIR
clone_repository() {
  git clone -c 'credential.https://github.com.helper=' \
    -c 'credential.https://github.com.helper=!gh auth git-credential' \
    "https://github.com/$1.git" "$2"
}

# Fail when the checkout in DIR has unresolved conflicts, and print how to recover.
# Usage: no_conflicts DIR
no_conflicts() {
  local files
  files=$(git -C "$1" diff --name-only --diff-filter=U) || return
  [[ -n "$files" ]] || return 0
  {
    echo "$1 has unresolved conflicts, so its sync task does not run:"
    echo "$files"
    echo "Resolve them there and run git add on each file. If git stash list shows an autostash, it holds"
    echo "your edits from before the pull. Drop it once you have them back."
  } >&2
  return 1
}

# Fast-forward the default branch of the clone in DIR to the one on origin, without switching
# branches. Git refuses when the branch diverged, or when another worktree has it checked out.
# --autostash stashes uncommitted changes to tracked files before the pull and pops them after.
# When the pop conflicts, the pull still succeeds and the changes stay in the stash, so check for
# conflicts too. Untracked files are not stashed, so the pull fails when upstream adds a file at an
# untracked file's path.
# Usage: update_default_branch DIR
update_default_branch() {
  local branch status=0
  branch=$(git -C "$1" symbolic-ref --short refs/remotes/origin/HEAD) || return 1
  branch=${branch#origin/}
  if [[ "$(git -C "$1" branch --show-current)" == "$branch" ]]; then
    git -C "$1" pull --quiet --ff-only --autostash origin "$branch" || status=$?
  else
    git -C "$1" fetch --quiet origin "$branch:$branch" || status=$?
  fi
  no_conflicts "$1" && return "$status"
}

# Run the mise sync task of the clone in DIR, if it has one, so each repository brings itself up to
# date as this one does. A clone of this repository is skipped, because its sync is the one running.
# Usage: run_repository_sync REPO DIR
run_repository_sync() {
  is_clone "$1" "$DOTFILES_DIR" && return 0
  mise -C "$2" tasks info sync >/dev/null 2>&1 || return 0
  info "Running mise run sync in $2..."
  mise -C "$2" run sync
}

# The repositories sync step. Clone each missing repository and fast-forward the default branch of
# the others, then run the sync task of each. A failure does not stop the rest, but fails the step at
# the end.
sync_repositories() {
  local repo dir failed=''
  # The credential helper runs gh, which mise installs as a shim. A new shell has not added the
  # shims to PATH yet.
  PATH="$HOME/.local/share/mise/shims:$PATH"
  # Fail instead of waiting for a username when there is no GitHub CLI login.
  export GIT_TERMINAL_PROMPT=0

  for repo in $(repositories); do
    dir=$(repository_dir "$repo")
    info "Syncing $repo into $dir..."
    if [[ ! -e "$dir" ]]; then
      clone_repository "$repo" "$dir"
    elif is_clone "$repo" "$dir"; then
      update_default_branch "$dir"
    else
      echo "$dir is not a clone of $repo" >&2
      false
    fi && run_repository_sync "$repo" "$dir" || failed+=" $repo"
  done

  [[ -z "$failed" ]] || error "Failed to sync:$failed"
}
