: "${__my_bin:?}"

my() {
  local __my_field
  local -a __my_reply=()
  {
    while IFS= read -r -d '' __my_field; do __my_reply+=("$__my_field"); done < <(
      local __my_status=0
      if ((BASH_VERSINFO[0] >= 4)) && [[ ${1-} == snippet || ${1-} == s ]]; then
        coproc __my_snippet_queries
        exec 7<&0 <&"${COPROC[0]}" 6<&0 <&7-
        exec 7>&1 >&"${COPROC[1]}" 5>&1 >&7-
        export __my_snippet_shell=1
      fi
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

__my_snippet_queries() {
  local __my_count __my_choice
  local -a __my_words COMPREPLY
  while IFS= read -r -d '' __my_count; do
    if [[ $__my_count == 0 ]]; then
      HISTTIMEFORMAT='' builtin history
      printf '\0'
      HISTTIMEFORMAT=+ builtin history
    else
      mapfile -d '' -t -n "$__my_count" __my_words
      COMPREPLY=()
      __my_snippet_complete "${__my_words[@]}" </dev/null >/dev/null 2>&1 || true
      for __my_choice in "${COMPREPLY[@]}"; do
        [[ -z $__my_choice ]] || printf '%s\0' "$__my_choice"
      done
    fi
    printf '\0'
  done
}

__my_snippet_complete() {
  if (($# == 1)); then
    mapfile -t COMPREPLY < <(compgen -c -- "$1")
    return
  fi
  local COMP_LINE="$*" COMP_CWORD=$(($# - 1)) COMP_KEY=9 COMP_TYPE=9
  local COMP_POINT=${#COMP_LINE} __my_spec __my_fn __my_start
  local -a COMP_WORDS=("$@")
  for __my_start in 1 2; do
    __my_spec=$(complete -p -- "$1" || complete -p -D) || return
    if [[ $__my_spec == *" -W '"* ]]; then
      local __my_list=${__my_spec#*" -W '"}
      __my_list=${__my_list%%\'*}
      [[ $__my_list != *['$`']* ]] && mapfile -t COMPREPLY < <(compgen -W "$__my_list" -- "${!#}")
      return
    fi
    [[ $__my_spec =~ [[:space:]]-F[[:space:]]([^[:space:]]+) ]] || return
    __my_fn=${BASH_REMATCH[1]}
    declare -F -- "$__my_fn" >/dev/null || return
    "$__my_fn" "$1" "${!#}" "${COMP_WORDS[COMP_CWORD - 1]}" && return
    [[ $? == 124 ]] || return
  done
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
