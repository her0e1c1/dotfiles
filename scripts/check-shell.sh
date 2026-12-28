#!/usr/bin/env bash

set -euo pipefail

git ls-files -z -- '*.sh' '*.bash' '*.bats' home/.bashrc home/.config/shell/profile home/.local/bin/{gcloud,bq,kubectl,k9s,gcp,google_cloud_platform_delete,nvim} | {
  files=()
  while IFS= read -r -d '' file; do
    files+=("$file")
  done

  status=0
  if [[ ${1:-} == --fix ]]; then
    patch=$(shellcheck --format=diff -- "${files[@]}" || [[ $? == 1 ]])
    if [[ -n $patch ]]; then
      printf '%s\n' "$patch" | git apply
    fi
    shfmt -i 2 -w -- "${files[@]}"
  else
    shfmt -i 2 -d -- "${files[@]}" || status=1
  fi

  shellcheck -- "${files[@]}" || status=1
  exit "$status"
}
