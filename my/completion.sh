# shellcheck shell=bash

__complete_my() {
  COMPREPLY=()
  local bin=${BASH_SOURCE[0]%/*}/bin/my
  [[ -x $bin ]] || return 0
  local choice
  while IFS= read -r choice; do
    [[ $choice == :* ]] && continue
    printf -v choice '%q' "$choice"
    COMPREPLY+=("$choice")
  done < <("$bin" __completeNoDesc "${COMP_WORDS[@]:1:COMP_CWORD}" 2>/dev/null)
}
complete -F __complete_my my
