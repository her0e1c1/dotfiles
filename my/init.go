package main

import (
	"fmt"
	"os"

	"github.com/spf13/cobra"
)

func initCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "init bash",
		Short:   "Print Bash functions, aliases, completions, a prompt hook and key bindings",
		Example: `  eval "$(my init bash)"`,
		Long: "Load the integration in Bash to change directories in the current shell. " +
			"Without it, navigation commands print the selected directory. " +
			"In interactive Bash, cd without arguments picks a directory. " +
			"Ctrl-T inserts paths and Ctrl-R searches command history.",
		ValidArgs: []string{"bash"},
		Args:      cobra.MatchAll(cobra.ExactArgs(1), cobra.OnlyValidArgs),
		RunE: func(*cobra.Command, []string) error {
			path, err := os.Executable()
			if err != nil {
				return err
			}
			_, err = fmt.Printf("__my_bin=%s\n%s", shellQuote(path), bashInit)
			return err
		},
	}
}

const bashInit = `my() {
  if [[ $# == 2 && ($1 == ch || $1 == command_history) && $2 == clean && -n ${HISTFILE-} ]]; then
    history -a || return
  fi
  local reply
  {
    reply=$(HISTFILE=${HISTFILE-} __PROFILE_LOADED=${__PROFILE_LOADED-} \
      "$__my_bin" --shell "$@" 3>&1 >&4 4>&-) || return
  } 4>&1
  eval "$reply"
}

# CHEATS: Copy standard input to the clipboard
copy() {
  my copy -- "$@"
}

__my_cd() {
  if [[ $# == 0 ]]; then
    my dh cd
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

__my_select_history() {
  local cmd
  cmd=$(HISTTIMEFORMAT='' history | "$__my_bin" ch pick --stdin -- "$READLINE_LINE") || return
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

if [[ $- == *i* ]]; then
  if [[ ${__PROFILE_LOADED-} == 0 && -f ${HISTFILE-} && -s $HISTFILE && -w $HISTFILE ]]; then
    my command_history clean >/dev/null
  fi

  # CHEATS: Pick a recent file and open it in $EDITOR
  alias vim='my vim --'
  # CHEATS: Create or enter a Git worktree with my worktree
  alias git_worktree="my worktree"
  # CHEATS: Search here with rg and open the match
  alias f="my grep --"
  # CHEATS: Pick a Markdown file and read it in glow
  alias md="my md --"
  # CHEATS: Enter a directory and list its files, or pick a recent directory
  alias cd="__my_cd"

  if [[ ${PROMPT_COMMAND-} != *'__my_hook'* ]]; then
    PROMPT_COMMAND="__my_hook${PROMPT_COMMAND:+;$PROMPT_COMMAND}"
  fi
  # CHEATS: Pick a running Docker container and open a shell in it
  bind -x '"\ew": my docker shell'
  # CHEATS: Pick a recent file and open it in $EDITOR
  bind -x '"\eo": my fh open'
  # CHEATS: Pick a recent directory and enter it
  bind '"\ed": "\C-e \C-a\C-k my dh cd\n\C-y\C-h"'
  # CHEATS: Pick paths below here and insert them
  bind -x '"\C-t": __my_insert_paths'
  # CHEATS: Search history with fzf
  bind -x '"\C-r": __my_select_history'
fi
`
