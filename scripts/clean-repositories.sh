#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Delete stale branches in this dotfiles checkout, then discard local changes and delete stale
# branches in the clones of the repositories that .env lists. mise run clean resets this checkout
# itself first, because a reset here could rewrite this script while it runs. Only each clone's main
# checkout is reset. Linked worktrees keep changes unless their branch goes.

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="$scripts_dir/../.env"

# shellcheck source=lib/env.sh
source "$scripts_dir/lib/env.sh"
# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"
# git_delete_local_branches is the same command that the shell offers.
# shellcheck source=../home/.profile
. "$scripts_dir/../home/.profile"

status=0
echo "== $scripts_dir/.."
(cd -- "$scripts_dir/.." && git_delete_local_branches -y) || status=1
for repo in $(repositories); do
  dir=$(repository_dir "$repo")
  # sync clones a missing repository, so there is nothing to clean yet.
  [[ -e "$dir" ]] || continue
  echo "== $dir"
  if is_clone "$repo" "$dir"; then
    # The status lists what goes. Ignored files such as .env stay. One failing repository must not
    # stop the rest.
    (cd -- "$dir" && git status --short && git reset --hard && git clean -fd &&
      git_delete_local_branches -y) || status=1
  else
    echo "❌ Left alone, because it is not a clone of $repo"
    status=1
  fi
done
exit "$status"
