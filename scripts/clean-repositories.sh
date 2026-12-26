#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=lib/env.sh
source "$scripts_dir/lib/env.sh"
# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"
# shellcheck source=../home/.config/shell/profile
. "$scripts_dir/../home/.config/shell/profile"

status=0
dir=$(dirname -- "$scripts_dir")
echo "== $dir"
operation_in_progress "$dir" || (cd -- "$dir" && git_delete_local_branches -y) || status=1
for repo in $(repositories); do
  dir=$(repository_dir "$repo")
  [[ -e "$dir" ]] || continue
  echo "== $dir"
  if is_clone "$repo" "$dir"; then
    ! operation_in_progress "$dir" || continue
    (cd -- "$dir" && git stash push --include-untracked -m 'mise run clean' &&
      git_delete_local_branches -y) || status=1
  else
    echo "❌ Left alone, because it is not a clone of $repo"
    status=1
  fi
done
exit "$status"
