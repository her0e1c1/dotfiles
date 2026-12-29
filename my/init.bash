: "${__my_bin:?}"

my() {
  local argc=$#
  if [[ ${!#} == --timestamps ]]; then
    argc=$((argc - 1))
  fi
  if [[ -n ${HISTFILE-} && (
    ($argc == 2 && $1 == hc && $2 == clean) ||
    ($argc == 3 && ($1 == history || $1 == h) && $2 == command && $3 == clean)) ]]; then
    history -a || return
  fi
  local reply
  {
    reply=$(HISTFILE=${HISTFILE-} __PROFILE_LOADED=${__PROFILE_LOADED-} \
      "$__my_bin" --shell "$@" 3>&1 >&4 4>&-) || return
  } 4>&1
  eval "$reply"
}

__my_cd() {
  if [[ $# == 0 ]]; then
    my hd cd
  elif declare -F cdls >/dev/null; then
    cdls "$1"
  else
    builtin cd -- "$1"
  fi
}

__my_edit() {
  "${EDITOR:-vi}" "$@"
}

__my_insert_paths() {
  local -a parts
  local selected
  mapfile -d '' -t parts < <("$__my_bin" path -- "${READLINE_LINE:0:READLINE_POINT}")
  ((${#parts[@]} > 1)) || return 0
  printf -v selected '%q ' "${parts[@]:1}"
  READLINE_LINE=${parts[0]}$selected${READLINE_LINE:READLINE_POINT}
  READLINE_POINT=$((${#parts[0]} + ${#selected}))
}

__my_insert_urls() {
  local -a urls
  local selected
  mapfile -t urls < <("$__my_bin" url --print)
  ((${#urls[@]})) || return 0
  printf -v selected "'%s' " "${urls[@]//\'/\'\\\'\'}"
  READLINE_LINE=${READLINE_LINE:0:READLINE_POINT}$selected${READLINE_LINE:READLINE_POINT}
  READLINE_POINT=$((READLINE_POINT + ${#selected}))
}

__my_select_history() {
  local cmd
  cmd=$(HISTTIMEFORMAT='' history | "$__my_bin" hc pick --stdin -- "$READLINE_LINE") || return
  READLINE_LINE=$cmd
  READLINE_POINT=${#cmd}
}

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

if [[ $- == *i* ]]; then
  # CHEATS: Search history with fzf
  bind -x '"\C-r": __my_select_history'
  # CHEATS: Insert URLs from tmux, repository files or Git history
  bind -x '"\emu": __my_insert_urls'
fi
