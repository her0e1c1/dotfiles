: "${__my_bin:?}"

my() {
  local __my_script
  {
    __my_script=$(HISTFILE=${HISTFILE-} "$__my_bin" --shell "$@" 3>&1 >&4 4>&-) || return
  } 4>&1
  eval "$__my_script"
}

my_readline() {
  my "$@" --insert -- "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"
}

__my_hook() {
  [[ -x $__my_bin ]] || return 0
  local previous=${__my_message-}
  __my_message=$("$__my_bin" --record "$PWD" 2>&1) && return 0
  [[ $__my_message == "$previous" ]] || printf '%s\n' "$__my_message" >&2
}

__complete_my() {
  COMPREPLY=()
  local i
  if [[ ${COMP_WORDS[1]-} == watch ]]; then
    for ((i = 2; i < COMP_CWORD; i++)); do
      if [[ ${COMP_WORDS[i]} == -- ]]; then
        if declare -F _command_offset >/dev/null; then
          _command_offset "$((i + 1))"
        fi
        return 0
      fi
    done
  fi
  local choice words=("${COMP_WORDS[@]:1:COMP_CWORD}")
  while IFS= read -r choice; do
    [[ $choice == :* ]] && continue
    printf -v choice '%q' "$choice"
    COMPREPLY+=("$choice")
  done < <("$__my_bin" __completeNoDesc "${words[@]//\\/}" 2>/dev/null)
}
complete -F __complete_my my

if [[ $- == *i* && ${PROMPT_COMMAND-} != *'__my_hook'* ]]; then
  PROMPT_COMMAND="__my_hook${PROMPT_COMMAND:+;$PROMPT_COMMAND}"
fi
