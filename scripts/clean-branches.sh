#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Delete stale local branches and their worktrees in the repositories that .env lists.

# The shell runs the function without pipefail, under which a pipe into `grep -q` can report a match
# as a failure.
set -e

env_file="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)/.env"
[[ -f $env_file ]] || exit 0
repositories=$(sed -n 's/^CLEAN_REPOSITORIES=//p' "$env_file")
[[ -n $repositories ]] || exit 0

# git_delete_local_branches is the same command that the shell offers.
# shellcheck source=../home/.profile
. "$(dirname -- "$env_file")/home/.profile"

status=0
IFS=: read -ra directories <<<"$repositories"
for directory in "${directories[@]}"; do
  # .env values are not shell expanded.
  directory=${directory/#\~/$HOME}
  echo "== $directory"
  # One broken entry must not stop the rest.
  (cd -- "$directory" && git_delete_local_branches -y) || status=1
done
exit "$status"
