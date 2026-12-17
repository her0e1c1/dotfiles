#!/usr/bin/env bash

set -euo pipefail

# The shell profile is sourced by bash, so a syntax error stops the shell setup halfway.
bash -n home/.config/shell/profile

# shfmt also formats the startup files, which have no .sh extension.
format_files=()
while IFS= read -r -d '' file; do
  format_files+=("$file")
done < <(git ls-files -z -- '*.sh' '*.bashrc' home/.config/shell/profile)

git ls-files -z -- '*.sh' | {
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
    shfmt -i 2 -w -- "${format_files[@]}"
  else
    # Keep going so one run reports both formatting and lint findings.
    shfmt -i 2 -d -- "${format_files[@]}" || status=1
  fi

  # -x follows the lib/ files that the scripts source.
  shellcheck -x -- "${files[@]}" || status=1
  exit "$status"
}
