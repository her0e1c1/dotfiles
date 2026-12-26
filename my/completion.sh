# shellcheck shell=bash

# Cobra's generated script needs bash-completion and evaluates the typed words, so that Tab would
# run a command substitution. Ask its hidden command instead, with the words as plain arguments.
__complete_my() {
  COMPREPLY=()
  local bin=${BASH_SOURCE[0]%/*}/bin/my
  [[ -x $bin ]] || return 0
  local choice
  while IFS= read -r choice; do
    # The last line is a directive for the shell, such as :4.
    [[ $choice == :* ]] || COMPREPLY+=("$choice")
  done < <("$bin" __completeNoDesc "${COMP_WORDS[@]:1:COMP_CWORD}" 2>/dev/null)
}
complete -F __complete_my my
