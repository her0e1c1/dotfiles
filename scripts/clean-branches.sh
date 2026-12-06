#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Delete stale local branches and their worktrees in the repositories that .env lists.

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="$scripts_dir/../.env"

# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"
# git_delete_local_branches is the same command that the shell offers.
# shellcheck source=../home/.profile
. "$scripts_dir/../home/.profile"

status=0
for repo in $(repositories); do
  dir=$(repository_dir "$repo")
  # sync clones a missing repository, so there is nothing to delete yet.
  [[ -e "$dir" ]] || continue
  echo "== $dir"
  if is_clone "$repo" "$dir"; then
    # One failing repository must not stop the rest.
    (cd -- "$dir" && git_delete_local_branches -y) || status=1
  else
    echo "❌ Left alone, because it is not a clone of $repo"
    status=1
  fi
done
exit "$status"
