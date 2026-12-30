: "${__my_bin:?}"

__my_shell_reply() {
  local __my_status=0
  if ((BASH_VERSINFO[0] >= 4)) && [[ ${1-} == snippet || ${1-} == s ]]; then
    coproc __my_snippet_queries
    { exec 5>&1 6<&2; } >&"${COPROC[1]}" 2<&"${COPROC[0]}"
    export __my_snippet_shell=1
  fi
  HISTFILE=${HISTFILE-} "$__my_bin" --shell "$@" 3>&1 >&4 4>&- || __my_status=$?
  printf '%d' "$__my_status"
}

my() {
  local __my_field
  local -a __my_reply=()
  while IFS= read -r -d '' __my_field; do
    __my_reply+=("$__my_field")
  done 4>&1 < <(__my_shell_reply "$@")
  [[ $__my_field == 0 ]] || return "${__my_field:-1}"
  local __my_count=${#__my_reply[@]}
  ((__my_count)) || return 0
  case ${__my_reply[0]} in
  cd | cd-quiet)
    ((__my_count == 2)) || return 1
    if [[ ${__my_reply[0]} == cd ]] && declare -F __my_cd >/dev/null; then
      __my_cd "${__my_reply[1]}"
    else
      builtin cd -- "${__my_reply[1]}"
    fi
    ;;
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

__my_snippet_queries() {
  local __my_count
  local -a __my_words
  while IFS= read -r -d '' __my_count; do
    mapfile -d '' -t -n "$__my_count" __my_words
    __my_snippet_query "${__my_words[@]}" </dev/null 2>/dev/null || true
    printf '\0'
  done
}

__my_snippet_query() {
  case $1 in
  history) HISTTIMEFORMAT=$2 builtin history ;;
  spec) complete -p -- "$2" || complete -p -D ;;
  commands) compgen -c -- "$2" ;;
  words) compgen -W "$2" -- "$3" ;;
  function)
    local __my_fn=$2 __my_choice
    declare -F -- "$__my_fn" >/dev/null || return
    shift 2
    local COMP_LINE="$*" COMP_CWORD=$(($# - 1)) COMP_KEY=9 COMP_TYPE=9
    local COMP_POINT=${#COMP_LINE} COMP_WORDS=("$@") COMPREPLY=()
    "$__my_fn" "$1" "${!#}" "${COMP_WORDS[COMP_CWORD - 1]}" >/dev/null
    printf '%d\0' "$?"
    for __my_choice in "${COMPREPLY[@]}"; do
      [[ -z $__my_choice ]] || printf '%s\0' "$__my_choice"
    done
    ;;
  *) return 1 ;;
  esac
}

__my_clean_history() {
  history -a || return
  HISTFILE=$HISTFILE "$__my_bin" "$@"
}

__my_hook() {
  [[ -x $__my_bin ]] || return 0
  local previous=${__my_message-}
  __my_message=$("$__my_bin" --record "$PWD" 2>&1) && return 0
  [[ $__my_message == "$previous" ]] || printf '%s\n' "$__my_message" >&2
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
