# shellcheck shell=bash

__complete_my() {
  COMPREPLY=()
  local -a choices=()
  if [[ $COMP_CWORD == 1 ]]; then
    choices=(command_history ch directory_history dh file_history fh repository_history rh branch_history bh port pt)
  elif [[ ${COMP_WORDS[1]} =~ ^(port|pt)$ ]]; then
    if [[ $COMP_CWORD == 2 && ! $2 =~ ^[0-9]+$ ]]; then
      choices=(list kill)
    elif [[ $COMP_CWORD == 2 || ($COMP_CWORD == 3 && ${COMP_WORDS[2]} =~ ^(list|kill)$ && $2 =~ ^[0-9]*$) ]]; then
      local port
      while IFS= read -r port; do
        choices+=("$port")
      done < <(lsof -nP -iTCP -sTCP:LISTEN -Fn 2>/dev/null | awk -F: '/^n.*:[0-9]+$/ { print $NF }' | sort -nu)
    fi
  elif [[ ${COMP_WORDS[1]} =~ ^(branch_history|bh)$ ]]; then
    if [[ $COMP_CWORD == 2 ]]; then
      choices=(list copy switch)
    elif [[ $COMP_CWORD == 3 && ${COMP_WORDS[2]} =~ ^(list|copy)$ ]]; then
      choices=(--all)
    fi
  elif [[ ${COMP_WORDS[1]} =~ ^(repository_history|rh)$ ]]; then
    [[ $COMP_CWORD == 2 ]] || return 0
    choices=(list cd copy)
  elif [[ ${COMP_WORDS[1]} =~ ^(directory_history|dh)$ && ${COMP_WORDS[2]} == list &&
    ($COMP_CWORD == 3 || ${COMP_WORDS[3]} == --repo) ]]; then
    [[ $COMP_CWORD == 3 ]] || return 0
    choices=(--repo)
  elif [[ ! ${COMP_WORDS[1]} =~ ^(command_history|ch|directory_history|dh|file_history|fh)$ ]]; then
    return 0
  elif [[ $COMP_CWORD == 2 ]]; then
    choices=(edit list copy delete clean)
    if [[ ${COMP_WORDS[1]} =~ ^(file_history|fh)$ ]]; then
      choices+=(open)
    fi
  elif ((COMP_CWORD > 3 && COMP_CWORD == ${#COMP_WORDS[@]} - 1)) &&
    [[ ${COMP_WORDS[2]} == list && ${COMP_WORDS[3]} != -- ]]; then
    local word query=""
    for word in "${COMP_WORDS[@]:3:COMP_CWORD-3}"; do
      [[ $word != --delete ]] || return 0
      query+=$word
    done
    # Bash keeps the quotes of an empty argument in COMP_WORDS.
    if [[ $query == *[![:space:]\"\']* ]]; then
      choices=(--delete)
    fi
  fi
  local choice
  for choice in "${choices[@]}"; do
    if [[ $choice == "$2"* ]]; then
      COMPREPLY+=("$choice")
    fi
  done
}
complete -F __complete_my my

# Homebrew and Debian install the same helpers under different prefixes.
# Docker's and kubectl's completions call bash-completion's helpers. Loading it
# also changes Tab completion for every other command.
if [[ -z ${BASH_COMPLETION_VERSINFO-} ]]; then
  [[ -r ${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion ]] || return 0
  # shellcheck source=/dev/null
  source "${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion"
fi

# CLIs whose subcommands print help for --help. Tab runs "<cli> <subcommand>
# --help" for these only. Other commands run --help only after "-", so plain
# file completion never runs the nvim wrapper. A command typed as a path, such
# as ./deploy.sh, never runs, because a local script may ignore --help and do
# its work.
__help_clis=" claude chrome-devtools npm "

# Print the long options that "<command> [subcommand...] --help" lists, and
# only --opt= when the help shows both --opt and --opt=. stdin is closed so a
# command that ignores --help cannot wait for input. "command" skips shell
# functions here and below: docker_remove_all ignores --help and deletes data.
__help_options() {
  command "$@" --help 2>&1 </dev/null | grep -oE -e '--[A-Za-z0-9][-A-Za-z0-9_]*=?' |
    awk '{ seen[$0] = 1 } END { for (o in seen) if (!((o "=") in seen)) print o }' | sort
}

# Print the subcommands that "<command> [subcommand...] --help" lists in its
# "...Commands:" sections, as commander.js, Cobra and clap print them. yargs
# starts each line with the command path, as in "chrome-devtools start", so
# skip the leading words that repeat the path.
__help_subcommands() {
  command "$@" --help 2>&1 </dev/null | awk -v path="$*" '
    BEGIN { depth = split(path, words, " ") }
    /Commands:$/ { listing = 1; next }
    !/^ / { listing = 0 }
    listing && /^  [a-z]/ {
      f = 1
      while (f <= depth && $f == words[f]) f++
      n = split($f, names, "|")
      for (i = 1; i <= n; i++) if (names[i] ~ /^[a-z][-_a-z0-9]*$/) print names[i]
    }'
}

# Complete subcommands, and options after "-", from the help of the subcommand
# being typed. Only listed subcommands join the path, so Tab never runs the
# command with an argument it did not list.
__complete_help() {
  [[ $1 != */* && $2 == -* || $__help_clis == *" $1 "* ]] || return 0
  local -a path=("$1")
  local subcommands word i
  subcommands=$(__help_subcommands "$1")
  for ((i = 1; i < COMP_CWORD; i++)); do
    word=${COMP_WORDS[i]}
    [[ -n $word && $'\n'$subcommands$'\n' == *$'\n'"$word"$'\n'* ]] || continue
    path+=("$word")
    subcommands=$(__help_subcommands "${path[@]}")
  done
  if [[ $2 == -* ]]; then
    mapfile -t COMPREPLY < <(compgen -W "$(__help_options "${path[@]}")" -- "$2")
    [[ ${COMPREPLY-} == *= ]] && compopt -o nospace
  else
    # Empty for most commands. -o default then completes file names.
    mapfile -t COMPREPLY < <(compgen -W "$subcommands" -- "$2")
  fi
  return 0
}

# Without a completion file, bash-completion completes only file names. Complete
# from --help instead. zsh's _gnu_generic does this only for names that the user
# registers. Here it applies to every command on PATH.
__complete_default() {
  _completion_loader "$@"
  local status=$?
  [[ $(complete -p -- "$1" 2>/dev/null) == *" -F "@(_minimal|_comp_complete_minimal)" "* ]] &&
    complete -o default -F __complete_help -- "$1"
  return "$status"
}
complete -D -F __complete_default

# The profile's watch function takes no options and never returns, and
# bash-completion's own file for watch runs "watch --help" after "-". Complete
# only the command that watch wraps, as bash-completion does for nohup.
complete -F _command watch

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

# A command that only puts fixed words in front of its arguments and then runs a CLI. Tab completes
# it as that CLI, as it does for an alias.
declare -A __cli_wrappers
# home/.local/bin/gcp runs the tasks of ~/dotfiles/gcp.
__cli_wrappers[gcp]="mise -C $HOME/dotfiles/gcp run"

__complete_cli() {
  # Git and Cobra use the word array. mise also reads the original line and cursor.
  local expansion=${BASH_ALIASES[$1]:-${__cli_wrappers[$1]-}}
  if [[ -n $expansion ]]; then
    local -a prefix
    read -r -a prefix <<<"$expansion"
    COMP_LINE=$expansion${COMP_LINE:${#1}}
    ((COMP_POINT += ${#expansion} - ${#1}))
    COMP_WORDS=("${prefix[@]}" "${COMP_WORDS[@]:1}")
    ((COMP_CWORD += ${#prefix[@]} - 1))
    set -- "${prefix[0]}" "$2" "${COMP_WORDS[COMP_CWORD - 1]}"
  fi

  local fn=${__cli_completers[${1##*/}]-} choice
  [[ -n $fn ]] || return 1
  # COMP_KEY is the last byte of the key sequence. Shift-Tab ends in Z (90).
  # It asks for insertable words (menu-complete), so gh and Docker omit descriptions.
  [[ $COMP_KEY == 90 ]] && local COMP_TYPE=37
  "$fn" "$@"
  # npm completes subcommands but not their options.
  if ((${#COMPREPLY[@]} == 0 && COMP_CWORD >= 2)) && [[ $2 == -* && ${COMP_WORDS[1]} != -* &&
    $__help_clis == *" $1 "* ]]; then
    mapfile -t COMPREPLY < <(compgen -W "$(__help_options "$1" "${COMP_WORDS[1]}")" -- "$2")
  fi
  [[ $COMP_KEY == 90 ]] && ((${#COMPREPLY[@]} > 1)) || return 0
  if choice=$(printf '%s\0' "${COMPREPLY[@]}" | fzf --read0); then
    COMPREPLY=("$choice")
  else
    # Esc must leave the line alone even when a filename matches.
    COMPREPLY=()
    compopt +o default +o bashdefault
  fi
}

for cli in git gh mise docker kubectl npm; do
  command -v "$cli" >/dev/null || continue
  __cli_completers[$cli]=__load_cli_completion
  __register_cli_completion -o default -F __load_cli_completion "$cli"
done
unset cli

# gcloud runs in a container, where Google's completion script cannot pass it the line. Ask the
# gcloud there for the commands, flags and flag values of its static command tree. It writes them
# to file descriptor 8, separated by vertical tabs. _ARGCOMPLETE_TRACE=static stops it before it
# calls the API for resource names, so Tab never waits for the network and completes file names
# instead. Closing stdin keeps the launcher from reading the keys typed meanwhile, and stderr
# holds its "No target is selected".
__complete_gcloud() {
  # shellcheck disable=SC2016
  mapfile -t -d $'\v' COMPREPLY < <("$HOME/dotfiles/gcp/run.sh" bash -c \
    '_ARGCOMPLETE=1 _ARGCOMPLETE_TRACE=static COMP_LINE=$1 COMP_POINT=${#1} gcloud 8>&1 >/dev/null' \
    _ "${COMP_LINE:0:COMP_POINT}" </dev/null 2>/dev/null)
  [[ ${COMPREPLY-} == *= ]] && compopt -o nospace
  return 0
}

# Complete the commands of bq from "bq help", as Google's completion script does. bq lists no
# flags of a command anywhere, so options come from --help as for other commands.
__complete_bq() {
  if [[ $2 == -* ]]; then
    __complete_help "$@"
    return
  fi
  local i
  for ((i = 1; i < COMP_CWORD; i++)); do
    [[ ${COMP_WORDS[i]} == -* ]] || return 0
  done
  mapfile -t COMPREPLY < <(compgen -W "$("$HOME/dotfiles/gcp/run.sh" bq help </dev/null 2>/dev/null |
    sed -n 's/^\([a-z][-a-z]*\)  .*/\1/p')" -- "$2")
}

for cli in gcloud bq; do
  command -v "$cli" >/dev/null || continue
  __cli_completers[$cli]=__complete_$cli
  __register_cli_completion -o default -F __complete_cli "$cli"
done
unset cli

# Complete the tasks of gcp/ and the options of a task. The gcp command sets the same ceiling, so
# Tab offers no task of the whole repository, such as sync.
__complete_gcp() {
  # mise's completion may not be loaded yet. The loader returns 124 after it loads one.
  [[ ${__cli_completers[mise]-} != __load_cli_completion ]] || __load_cli_completion mise || true
  MISE_CEILING_PATHS="$HOME/dotfiles" __complete_cli "$@"
}
command -v gcp >/dev/null && complete -o default -F __complete_gcp gcp
if command -v fzf >/dev/null; then
  bind '"\e[Z": complete'
fi
