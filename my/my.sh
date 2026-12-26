# shellcheck shell=bash
# ShellCheck starts at the profile when it follows these sources.
# shellcheck source-path=my

source "${BASH_SOURCE[0]%/*}/history.sh" || return
source "${BASH_SOURCE[0]%/*}/port.sh" || return
source "${BASH_SOURCE[0]%/*}/ip.sh" || return
source "${BASH_SOURCE[0]%/*}/env.sh" || return
source "${BASH_SOURCE[0]%/*}/doctor.sh" || return
if [[ $- == *i* ]]; then
  source "${BASH_SOURCE[0]%/*}/completion.sh" || return
fi

_my_usage() {
  echo "Usage: my {command_history|ch|directory_history|dh|file_history|fh} {edit | list [term ... [--delete]] | copy [query] | delete [query] | clean}" >&2
  echo "       my {file_history|fh} open [query]" >&2
  echo "       my {repository_history|rh} [list [term ...] | cd [query] | copy [query]]" >&2
  echo "       my {branch_history|bh} [list [--all] [term ...] | copy [--all] [query] | switch [query]]" >&2
  echo "       my {port|pt} [list [PORT] | {find|open|info|cd|kill} PORT | pick [info|open|cd]]" >&2
  echo "       my ip [local|global]" >&2
  echo "       my go [query]" >&2
  echo "       my env" >&2
  echo "       my doctor" >&2
  return 2
}

my() {
  case ${1-} in
  command_history | ch) _my_history ch "$@" ;;
  directory_history | dh) _my_history dh "$@" ;;
  file_history | fh) _my_history fh "$@" ;;
  branch_history | bh) _my_history bh "$@" ;;
  repository_history | rh) _my_history rh "$@" ;;
  go) _my_go "${@:2}" ;;
  port | pt) _my_port "${@:2}" ;;
  ip) _my_ip "${@:2}" ;;
  env) _my_env "${@:2}" ;;
  doctor) _my_doctor "${@:2}" ;;
  *) _my_usage ;;
  esac
}
