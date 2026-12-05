# shellcheck shell=bash

# The GitHub repositories that REPOSITORIES in $ENV_FILE lists as owner/name, separated by commas.
# Each one lives in ~/repo/NAME. Shared by the repositories sync step, doctor.sh, clean-branches.sh,
# and github.sh. Runs under macOS /bin/bash 3.2.

# Print each listed repository as owner/name, a tab, and its directory, one per line. Fail on an
# entry that is not a plain owner/name, before any caller acts on the list.
repositories() {
  local value entry entries=() pattern='^[A-Za-z0-9-]+/[A-Za-z0-9._-]+$'
  [[ -f "$ENV_FILE" ]] || return 0
  value=$(sed -n 's/^REPOSITORIES=//p' "$ENV_FILE") || error "Could not read $ENV_FILE"
  # Join repeated keys into one list.
  IFS=, read -ra entries <<<"${value//$'\n'/,}"
  # Bash 3.2 treats an empty array as unset.
  for entry in ${entries[@]+"${entries[@]}"}; do
    [[ -n "$entry" ]] || continue
    if [[ ! "$entry" =~ $pattern || "${entry#*/}" == . || "${entry#*/}" == .. || "$entry" == *.git ]]; then
      error "REPOSITORIES in $ENV_FILE needs owner/name entries separated by commas, not: $entry"
    fi
    printf '%s\t%s\n' "$entry" "$HOME/repo/${entry#*/}"
  done
}

# Succeed when DIR is the top of a work tree whose origin is REPO on github.com. Otherwise print why
# not and fail. The raw origin is read, because `git remote get-url` applies url.*.insteadOf.
# Usage: check_clone REPO DIR
check_clone() {
  local repo=$1 dir=$2 top origin
  # A bare repository and a directory inside another work tree both fail this.
  if ! top=$(git -C "$dir" rev-parse --show-toplevel 2>/dev/null) ||
    [[ "$top" != "$(CDPATH='' cd -P -- "$dir" && pwd)" ]]; then
    echo "not a Git work tree"
    return 1
  fi
  origin=$(git -C "$dir" config --get remote.origin.url) || {
    echo "no origin remote"
    return 1
  }
  case $origin in
  https://github.com/"$repo" | https://github.com/"$repo".git) ;;
  git@github.com:"$repo" | git@github.com:"$repo".git) ;;
  ssh://git@github.com/"$repo" | ssh://git@github.com/"$repo".git) ;;
  *)
    echo "origin is $origin"
    return 1
    ;;
  esac
}

# Clone REPO from github.com over HTTPS into DIR, with the GitHub CLI login as the credential helper.
# The clone keeps the helper, so later fetches of a private repository use it too.
# Usage: clone_repository REPO DIR
clone_repository() {
  git clone -c 'credential.https://github.com.helper=' \
    -c 'credential.https://github.com.helper=!gh auth git-credential' \
    "https://github.com/$1.git" "$2"
}

# Fast-forward the default branch of the clone in DIR to the one on origin, wherever it is checked
# out. Never switch branches or discard changes. A branch that diverged from origin fails.
# Usage: update_default_branch DIR
update_default_branch() {
  local dir=$1 branch remote worktree
  # The remote's HEAD, since refs/remotes/origin/HEAD is only set at clone time.
  branch=$(git -C "$dir" ls-remote --symref origin HEAD |
    awk '$1 == "ref:" && $3 == "HEAD" { sub("^refs/heads/", "", $2); print $2 }')
  [[ -n "$branch" ]] || {
    echo "could not read the default branch of origin"
    return 1
  }
  remote="refs/remotes/origin/$branch"
  git -C "$dir" fetch --quiet origin "+refs/heads/$branch:$remote" || return 1

  if ! git -C "$dir" show-ref --verify --quiet "refs/heads/$branch"; then
    git -C "$dir" branch --quiet "$branch" "$remote" || return 1
    echo "created $branch"
    return
  fi
  if git -C "$dir" merge-base --is-ancestor "$remote" "refs/heads/$branch"; then
    echo "$branch is up to date"
    return
  fi
  if ! git -C "$dir" merge-base --is-ancestor "refs/heads/$branch" "$remote"; then
    echo "$branch diverged from origin/$branch"
    return 1
  fi

  worktree=$(git -C "$dir" worktree list --porcelain | awk -v ref="branch refs/heads/$branch" '
    /^worktree / { path = substr($0, 10) }
    $0 == ref { print path; exit }
  ')
  if [[ -n "$worktree" ]]; then
    # Keeps uncommitted changes, and stops when the update would overwrite one.
    git -C "$worktree" merge --quiet --ff-only "$remote" || return 1
  else
    # Refuses a branch that a worktree has checked out or is rebasing.
    git -C "$dir" branch --quiet --force "$branch" "$remote" || return 1
  fi
  echo "fast-forwarded $branch"
}

# The repositories sync step. Clone each missing repository and fast-forward the default branch of
# the others. A failure does not stop the rest, but fails the step at the end.
sync_repositories() {
  local list repo dir reason failed=0
  list=$(repositories) || exit 1
  [[ -n "$list" ]] || return 0
  info "Syncing repositories..."
  # The credential helper runs gh, which mise installs as a shim. A new shell has not added the
  # shims to PATH yet.
  PATH="$HOME/.local/share/mise/shims:$PATH"
  # Fail instead of waiting for a username when there is no GitHub CLI login.
  export GIT_TERMINAL_PROMPT=0

  # Read from fd 3 so that git and gh cannot consume the list.
  while IFS=$'\t' read -r repo dir <&3; do
    if [[ ! -e "$dir" && ! -L "$dir" ]]; then
      echo "  $repo: cloning into $dir"
      clone_repository "$repo" "$dir" || {
        echo "  ❌ $repo: clone failed"
        failed=$((failed + 1))
      }
    elif ! reason=$(check_clone "$repo" "$dir"); then
      echo "  ❌ $repo: left $dir alone: $reason"
      failed=$((failed + 1))
    elif reason=$(update_default_branch "$dir"); then
      echo "  $repo: $reason"
    else
      echo "  ❌ $repo: ${reason:-update failed}"
      failed=$((failed + 1))
    fi
  done 3<<<"$list"

  ((failed == 0)) || error "Failed to sync $failed repositories"
  success "Repositories synced"
}
