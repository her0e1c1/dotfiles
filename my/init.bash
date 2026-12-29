: "${__my_bin:?}"

my() {
  local __my_field
  local -a __my_reply=()
  {
    while IFS= read -r -d '' __my_field; do __my_reply+=("$__my_field"); done < <(
      local __my_status=0
      HISTFILE=${HISTFILE-} "$__my_bin" --shell "$@" 3>&1 >&4 4>&- || __my_status=$?
      printf '%d' "$__my_status"
    )
  } 4>&1
  [[ $__my_field == 0 ]] || return "${__my_field:-1}"
  local __my_count=${#__my_reply[@]}
  ((__my_count)) || return 0
  case ${__my_reply[0]} in
  cd) ((__my_count == 2)) && __my_cd "${__my_reply[1]}" ;;
  cd-quiet) ((__my_count == 2)) && builtin cd -- "${__my_reply[1]}" ;;
  edit) ((__my_count > 1)) && "${EDITOR:-vi}" "${__my_reply[@]:1}" ;;
  history-append) ((__my_count == 1)) && __my_clean_history "$@" ;;
  history-clear) ((__my_count == 1)) && builtin history -c ;;
  readline)
    ((__my_count == 3)) || return 1
    READLINE_LINE=${__my_reply[1]}${__my_reply[2]}
    READLINE_POINT=${#__my_reply[1]}
    ;;
  *) return 1 ;;
  esac
}

my_readline() {
  my "$@" --insert -- "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"
}

__my_clean_history() {
  history -a || return
  HISTFILE=$HISTFILE "$__my_bin" "$@"
}

if ! declare -F __my_cd >/dev/null; then
  __my_cd() { builtin cd -- "$1"; }
fi

__my_hook() {
  [[ -x $__my_bin ]] || return 0
  local message
  if message=$("$__my_bin" --record "$PWD" 2>&1); then
    __my_message=
  elif [[ $message != "${__my_message-}" ]]; then
    __my_message=$message
    printf '%s\n' "$message" >&2
  fi
}

__complete_my() {
  COMPREPLY=()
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
