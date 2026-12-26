#!/usr/bin/env bash

set -euo pipefail

# The startup files and the commands in home/.local/bin have no .sh extension. .shellcheckrc lets
# ShellCheck follow the files that each script sources.
git ls-files -z -- '*.sh' '*.bats' home/.bashrc home/.config/shell/profile home/.local/bin/{gcloud,bq,kubectl,k9s,gcp,google_cloud_platform_delete,nvim} | {
  files=()
  while IFS= read -r -d '' file; do
    files+=("$file")
  done

  status=0
  if [[ ${1:-} == --fix ]]; then
    # Exit 1 indicates lint findings. Other failures must stop before applying a patch.
    patch=$(shellcheck --format=diff -- "${files[@]}" || [[ $? == 1 ]])
    if [[ -n $patch ]]; then
      printf '%s\n' "$patch" | git apply
    fi
    # Format after patching. Both steps write the same files, so they cannot run as parallel tasks.
    shfmt -i 2 -w -- "${files[@]}"
  else
    # Keep going so one run reports both formatting and lint findings.
    shfmt -i 2 -d -- "${files[@]}" || status=1
  fi

  shellcheck -- "${files[@]}" || status=1
  exit "$status"
}
