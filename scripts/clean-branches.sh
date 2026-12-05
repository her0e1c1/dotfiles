#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Delete stale local branches and their worktrees in the repositories that .env lists.

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="$scripts_dir/../.env"

# shellcheck source=lib/common.sh
source "$scripts_dir/lib/common.sh"
# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"

list=$(repositories)
[[ -n $list ]] || exit 0

# git_delete_local_branches is the same command that the shell offers.
# shellcheck source=../home/.profile
. "$scripts_dir/../home/.profile"

status=0
while IFS=$'\t' read -r repo dir <&3; do
  echo "== $dir"
  if [[ ! -e "$dir" && ! -L "$dir" ]]; then
    echo "Not cloned, so nothing to delete"
  elif ! reason=$(check_clone "$repo" "$dir"); then
    echo "❌ Left alone, because it is not a clone of $repo: $reason"
    status=1
  else
    # One failing repository must not stop the rest.
    (cd -- "$dir" && git_delete_local_branches -y) || status=1
  fi
done 3<<<"$list"
exit "$status"
