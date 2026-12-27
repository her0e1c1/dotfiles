# shellcheck shell=bash

repositories() {
  env_value REPOSITORIES | tr ',' ' '
}

repository_dir() {
  echo "$HOME/repo/${1#*/}"
}

is_clone() {
  [[ -e "$2/.git" && "$(git -C "$2" config --get remote.origin.url)" =~ [/@]github\.com[:/]"$1"(\.git)?$ ]]
}

operation_in_progress() {
  local entry path
  for entry in rebase-merge:rebase rebase-apply:rebase MERGE_HEAD:merge \
    CHERRY_PICK_HEAD:cherry-pick REVERT_HEAD:revert; do
    path=$(git -C "$1" rev-parse --git-path "${entry%:*}") || return 1
    [[ "$path" == /* ]] || path="$1/$path"
    if [[ -e "$path" ]]; then
      echo "Left $1 alone, because a ${entry#*:} is in progress. Finish or abort it first."
      return 0
    fi
  done
  return 1
}

clone_repository() {
  git clone -c 'credential.https://github.com.helper=' \
    -c 'credential.https://github.com.helper=!gh auth git-credential' \
    "https://github.com/$1.git" "$2"
}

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

run_repository_sync() {
  is_clone "$1" "$DOTFILES_DIR" && return 0
  if ! mise -C "$2" tasks ls >/dev/null; then
    echo "Could not read the mise tasks in $2, so its sync task does not run. Fix the config there." >&2
    return 1
  fi
  mise -C "$2" tasks info sync >/dev/null 2>&1 || return 0
  info "Running mise run sync in $2..."
  mise -C "$2" run sync
}

sync_repositories() {
  local repo dir failed=''
  PATH="$HOME/.local/share/mise/shims:$PATH"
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
