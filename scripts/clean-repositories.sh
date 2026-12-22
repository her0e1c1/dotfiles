#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Delete stale branches in this dotfiles checkout, then stash local changes and delete stale
# branches in the clones of the repositories that .env lists. clean.sh stashes this checkout itself
# first, because a stash here could rewrite this script while it runs. Only each clone's main
# checkout is stashed. Linked worktrees keep changes unless their branch goes. A checkout in the
# middle of a merge or rebase is left alone, which is not a failure.

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=lib/env.sh
source "$scripts_dir/lib/env.sh"
# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"
# git_delete_local_branches is the same command that the shell offers.
# shellcheck source=../home/.config/shell/profile
. "$scripts_dir/../home/.config/shell/profile"

status=0
dir=$(dirname -- "$scripts_dir")
echo "== $dir"
operation_in_progress "$dir" || (cd -- "$dir" && git_delete_local_branches -y) || status=1
for repo in $(repositories); do
  dir=$(repository_dir "$repo")
  # sync clones a missing repository, so there is nothing to clean yet.
  [[ -e "$dir" ]] || continue
  echo "== $dir"
  if is_clone "$repo" "$dir"; then
    ! operation_in_progress "$dir" || continue
    # The stash keeps the changes recoverable without asking. Ignored files such as .env stay. One
    # failing repository must not stop the rest.
    (cd -- "$dir" && git stash push --include-untracked -m 'mise run clean' &&
      git_delete_local_branches -y) || status=1
  else
    echo "❌ Left alone, because it is not a clone of $repo"
    status=1
  fi
done
exit "$status"
