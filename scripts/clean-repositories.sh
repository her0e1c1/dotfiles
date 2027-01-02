#!/bin/bash
# shellcheck source-path=SCRIPTDIR

set -e

scripts_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=lib/env.sh
source "$scripts_dir/lib/env.sh"
# shellcheck source=lib/repositories.sh
source "$scripts_dir/lib/repositories.sh"

status=0
dir=$(dirname -- "$scripts_dir")
my=$HOME/.local/bin/my
if ! "$scripts_dir/my-binary.sh" check; then
  printf 'Missing or outdated my binary. Run: mise -C %q run my:install\n' "$dir" >&2
  exit 1
fi
PATH="$PATH:$HOME/.local/share/mise/shims"
echo "== $dir"
operation_in_progress "$dir" || (cd -- "$dir" && "$my" worktree purge --branches -y) || status=1
for repo in $(repositories); do
  dir=$(repository_dir "$repo")
  [[ -e "$dir" ]] || continue
  echo "== $dir"
  if is_clone "$repo" "$dir"; then
    ! operation_in_progress "$dir" || continue
    (cd -- "$dir" && git stash push --include-untracked -m 'mise run clean' &&
      "$my" worktree purge --branches -y) || status=1
  else
    echo "❌ Left alone, because it is not a clone of $repo"
    status=1
  fi
done
exit "$status"
