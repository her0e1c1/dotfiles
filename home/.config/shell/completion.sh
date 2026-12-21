# shellcheck shell=bash

# Homebrew and Debian install the same helpers under different prefixes.
# Docker's and kubectl's completions call bash-completion's helpers. Loading it
# also changes Tab completion for every other command.
if [[ -z ${BASH_COMPLETION_VERSINFO-} ]]; then
  [[ -r ${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion ]] || return 0
  # shellcheck source=/dev/null
  source "${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion"
fi

# Without a completion file, bash-completion completes only file names. Complete
# options from --help instead, like zsh's _gnu_generic.
__complete_default() {
  _completion_loader "$@"
  local status=$?
  [[ $(complete -p -- "$1" 2>/dev/null) == *" -F "@(_minimal|_comp_complete_minimal)" "* ]] &&
    complete -F _longopt -- "$1"
  return "$status"
}
complete -D -F __complete_default

declare -A __cli_completers

# bash-completion's default loader runs before Bash expands aliases. Register
# the same handler for each CLI and its aliases. Other commands keep the loader.
__register_cli_completion() {
  # Like complete, take the command name as the last argument.
  local cmd=${!#} name
  for name in "${!BASH_ALIASES[@]}"; do
    [[ ${BASH_ALIASES[$name]%% *} == "$cmd" ]] && set -- "$@" "$name"
  done
  complete "$@"
}

# Generate each CLI's completion on first use. Preserve its complete -o options
# (e.g. Git's nospace) and let Bash retry the same key with the new handler.
__load_cli_completion() {
  local expansion=${BASH_ALIASES[$1]:-${1##*/}}
  local cmd=${expansion%% *}
  # An alias may have been changed or removed since the profile was read.
  [[ ${__cli_completers[$cmd]-} == __load_cli_completion ]] || return 1
  if [[ $cmd == git ]]; then
    # shellcheck source=/dev/null
    source "${HOMEBREW_PREFIX:-/usr}/share/bash-completion/completions/git"
  else
    # shellcheck source=/dev/null
    source <(command "$cmd" completion bash)
  fi

  # These CLIs register "complete [options] -F function command".
  local -a spec
  read -r -a spec <<<"$(complete -p "$cmd")"
  [[ ${spec[-3]} == -F && ${spec[-2]} != __load_cli_completion ]] || return 1
  __cli_completers[$cmd]=${spec[-2]}
  spec[-2]=__complete_cli
  __register_cli_completion "${spec[@]:1}"
  return 124
}

__complete_cli() {
  # Git and Cobra use the word array. mise also reads the original line and cursor.
  local expansion=${BASH_ALIASES[$1]-}
  if [[ -n $expansion ]]; then
    local -a prefix
    read -r -a prefix <<<"$expansion"
    COMP_LINE=$expansion${COMP_LINE:${#1}}
    ((COMP_POINT += ${#expansion} - ${#1}))
    COMP_WORDS=("${prefix[@]}" "${COMP_WORDS[@]:1}")
    ((COMP_CWORD += ${#prefix[@]} - 1))
    set -- "${prefix[0]}" "$2" "${COMP_WORDS[COMP_CWORD - 1]}"
  fi

  local fn=${__cli_completers[${1##*/}]-}
  [[ -n $fn ]] || return 1
  # COMP_KEY is the last byte of the key sequence. Shift-Tab ends in Z (90).
  if [[ $COMP_KEY != 90 ]]; then
    "$fn" "$@"
    return
  fi

  # Ask for insertable words (menu-complete), so gh and Docker omit descriptions.
  local COMP_TYPE=37 choice
  "$fn" "$@"
  ((${#COMPREPLY[@]} > 1)) || return 0
  if choice=$(printf '%s\0' "${COMPREPLY[@]}" | fzf --read0); then
    COMPREPLY=("$choice")
  else
    # Esc must leave the line alone even when a filename matches.
    COMPREPLY=()
    compopt +o default +o bashdefault
  fi
}

for cli in git gh mise docker kubectl; do
  command -v "$cli" >/dev/null || continue
  __cli_completers[$cli]=__load_cli_completion
  __register_cli_completion -o default -F __load_cli_completion "$cli"
done
unset cli
if command -v fzf >/dev/null; then
  bind '"\e[Z": complete'
fi
