#!/usr/bin/env bash

set -euo pipefail

# A syntax error stops the shell setup halfway. sh login shells also read .profile, so it must stay
# POSIX sh.
sh -n home/.profile
bash -n home/.bashrc

# These files have no .sh extension. shfmt formats all of them. ShellCheck lints all but .bashrc,
# whose interactive helpers predate the lint.
git ls-files -z -- '*.sh' home/.profile 'home/.local/bin/*' 'neovim/bin/*' | {
  files=()
  while IFS= read -r -d '' file; do
    files+=("$file")
  done
  if [[ ${#files[@]} -eq 0 ]]; then
    exit 0
  fi

  status=0
  if [[ ${1:-} == --fix ]]; then
    # Exit 1 indicates lint findings. Other failures must stop before applying a patch.
    patch=$(shellcheck -x --format=diff -- "${files[@]}" || [[ $? == 1 ]])
    if [[ -n $patch ]]; then
      printf '%s\n' "$patch" | git apply
    fi
    # Format after patching. Both steps write the same files, so they cannot run as parallel tasks.
    shfmt -i 2 -w -- home/.bashrc "${files[@]}"
  else
    # Keep going so one run reports both formatting and lint findings.
    shfmt -i 2 -d -- home/.bashrc "${files[@]}" || status=1
  fi

  # -x follows the lib/ files that the scripts source.
  shellcheck -x -- "${files[@]}" || status=1
  exit "$status"
}
