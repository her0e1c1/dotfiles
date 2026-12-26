# shellcheck shell=bash

__complete_my() {
  COMPREPLY=()
  local bin=${BASH_SOURCE[0]%/*}/bin/my
  [[ -x $bin ]] || return 0
  # --delete only has meaning as the final word.
  if ((COMP_CWORD > 3 && COMP_CWORD < ${#COMP_WORDS[@]} - 1)); then
    return 0
  fi
  local choice
  while IFS= read -r choice; do
    COMPREPLY+=("$choice")
  done < <("$bin" --complete "${COMP_WORDS[@]:1:COMP_CWORD}")
}
complete -F __complete_my my
