# shellcheck shell=bash
# shellcheck source-path=my

__my_bin=${BASH_SOURCE[0]%/*}/bin/my

my() {
  if [[ $# == 2 && ($1 == ch || $1 == command_history) && $2 == clean && -n ${HISTFILE-} ]]; then
    # Include this invocation when removing duplicates from the shared file.
    history -a || return
  fi

  # Capture only the action on fd 3. Keep stdout on its original terminal or pipe.
  local reply value
  {
    reply=$(HISTFILE=${HISTFILE-} MYDIRS_HISTORY=$MYDIRS_HISTORY RECENT_FILES=$RECENT_FILES \
      __PROFILE_LOADED=$__PROFILE_LOADED "$__my_bin" --shell "$@" 3>&1 >&4 4>&-) || return
  } 4>&1

  # Treat all selected text as data, including literal shell syntax and newlines.
  value=${reply%$'\n'*}
  case ${reply##*$'\n'} in
  '') return 0 ;;
  cd) builtin cd -- "$value" ;;
  cdls) cdls "$value" ;;
  open_file) open_file "$value" ;;
  edit) "$EDITOR" "$value" ;;
  copy)
    # shellcheck disable=SC2119
    printf '%s' "$value" | copy
    ;;
  *) return 1 ;;
  esac
}

if [[ $- == *i* ]]; then
  source "${BASH_SOURCE[0]%/*}/completion.sh" || return
fi
