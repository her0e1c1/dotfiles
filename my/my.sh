# shellcheck shell=bash
# shellcheck source-path=my

__my_bin=${BASH_SOURCE[0]%/*}/bin/my

__my_missing() {
  printf '⚠️ my is not built. Run: mise -C %q run my:build\n' "${__my_bin%/my/bin/my}" >&2
}

__my_message=
__my_hook() {
  [[ -x $__my_bin ]] || return 0
  local message
  if message=$("$__my_bin" "$@" 2>&1); then
    __my_message=
  elif [[ $message != "$__my_message" ]]; then
    __my_message=$message
    printf '%s\n' "$message" >&2
  fi
}

my() {
  if [[ ! -x $__my_bin ]]; then
    __my_missing
    return 127
  fi
  if [[ $# == 2 && ($1 == ch || $1 == command_history) && $2 == clean && -n ${HISTFILE-} ]]; then
    history -a || return
  fi

  local reply value
  {
    reply=$(HISTFILE=${HISTFILE-} __PROFILE_LOADED=$__PROFILE_LOADED \
      "$__my_bin" --shell "$@" 3>&1 >&4 4>&-) || return
  } 4>&1

  value=${reply%$'\n'*}
  case ${reply##*$'\n'} in
  '') return 0 ;;
  cd) builtin cd -- "$value" ;;
  cdls) cdls "$value" ;;
  open_file) open_file "$value" ;;
  open_file_at) open_file "${value%$'\n'*}" "${value##*$'\n'}" ;;
  edit) "$EDITOR" "$value" ;;
  copy)
    # shellcheck disable=SC2119
    printf '%s' "$value" | copy
    ;;
  *) return 1 ;;
  esac
}

__my_cd() {
  if [[ $# -eq 0 ]]; then
    my dh cd
  else
    cdls "$1"
  fi
}

__my_vim() {
  if [[ $# -gt 1 ]] || [[ "${1-}" == [-+]* ]] || [[ -d "${1-}" ]]; then
    "$EDITOR" "$@"
  elif [[ $# -eq 1 ]]; then
    [[ -f "$1" ]] || touch -- "$1" || return
    open_file "$1"
  else
    my fh open
  fi
}

__my_insert_paths() {
  local -a paths
  local before word selected
  local breaks='[:space:]=<>|;&('
  local pattern="^(([^\\]|\\\\.)*[$breaks])?(([^\\$breaks]|\\\\.)*\\\\?)\$"
  [[ ${READLINE_LINE:0:READLINE_POINT} =~ $pattern ]]
  before=${BASH_REMATCH[1]} word=${BASH_REMATCH[3]}
  [[ $word != ./* ]] || before+=./ word=${word#./}
  mapfile -d '' -t paths < <(fzf --walker=file,dir,follow,hidden --multi --print0 \
    --scheme=path --tiebreak=pathname,index --keep-right --filepath-word \
    --prompt 'Path > ' --query="${word//\\/}")
  ((${#paths[@]})) || return 0
  printf -v selected '%q ' "${paths[@]}"
  READLINE_LINE=$before$selected${READLINE_LINE:READLINE_POINT}
  READLINE_POINT=$((${#before} + ${#selected}))
}

__my_select_history() {
  local cmd
  cmd=$(HISTTIMEFORMAT='' history | my ch pick --stdin -- "$READLINE_LINE") || return
  READLINE_LINE=$cmd
  READLINE_POINT=${#cmd}
}

if [[ $- == *i* ]]; then
  [[ -x $__my_bin ]] || __my_missing
  source "${BASH_SOURCE[0]%/*}/completion.sh" || return
fi
