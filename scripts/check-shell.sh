#!/usr/bin/env bash

set -euo pipefail

# .profile is sourced by bash, so a syntax error stops the shell setup halfway.
bash -n home/.profile

git ls-files -z -- '*.sh' | {
  files=()
  while IFS= read -r -d '' file; do
    files+=("$file")
  done
  if [[ ${#files[@]} -eq 0 ]]; then
    exit 0
  fi

  if [[ ${1:-} == --fix ]]; then
    # Exit 1 indicates lint findings. Other failures must stop before applying a patch.
    patch=$(shellcheck -x --format=diff -- "${files[@]}" || [[ $? == 1 ]])
    if [[ -n $patch ]]; then
      printf '%s\n' "$patch" | git apply
    fi
  fi

  # -x follows the lib/ files that install.sh sources.
  shellcheck -x -- "${files[@]}"
}
