# shellcheck shell=bash

__complete_my() {
  COMPREPLY=()
  local bin=${BASH_SOURCE[0]%/*}/bin/my
  [[ -x $bin ]] || return 0
  local choice
  while IFS= read -r choice; do
    # --delete only has meaning as the final word.
    if [[ $choice == --delete ]] && ((COMP_CWORD < ${#COMP_WORDS[@]} - 1)); then
      continue
    fi
    COMPREPLY+=("$choice")
  done < <("$bin" --complete "${COMP_WORDS[@]:1:COMP_CWORD}")
}
complete -F __complete_my my
