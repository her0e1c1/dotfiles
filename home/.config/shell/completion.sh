# shellcheck shell=bash

if [[ -z ${BASH_COMPLETION_VERSINFO-} ]]; then
  [[ -r ${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion ]] || return 0
  # shellcheck source=/dev/null
  source "${HOMEBREW_PREFIX:-/usr}/share/bash-completion/bash_completion"
fi

__help_clis=" claude chrome-devtools npm "

__help_options() {
  if [[ $1 == gcp ]]; then
    {
      command "$@" --help </dev/null 2>/dev/null | grep -E '^Usage: gcp |^ +\[' | tr '[]| ' '\n' | grep '^-'
      printf '%s\n' -h --help
    } | sort -u
    return
  fi
  command "$@" --help 2>&1 </dev/null | grep -oE -e '--[A-Za-z0-9][-A-Za-z0-9_]*=?' |
    awk '{ seen[$0] = 1 } END { for (o in seen) if (!((o "=") in seen)) print o }' | sort
}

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

__complete_help() {
  [[ $1 != */* && $2 == -* || $__help_clis == *" $1 "* ]] || return 0
  __complete_command_help "$@"
}

__complete_command_help() {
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
    mapfile -t COMPREPLY < <(compgen -W "$subcommands" -- "$2")
  fi
  return 0
}

__complete_default() {
  _completion_loader "$@"
  local status=$?
  [[ $(complete -p -- "$1" 2>/dev/null) == *" -F "@(_minimal|_comp_complete_minimal)" "* ]] &&
    complete -o default -F __complete_help -- "$1"
  return "$status"
}
complete -D -F __complete_default

complete -F _command watch

declare -A __cli_completers

__register_cli_completion() {
  local cmd=${!#} name
  for name in "${!BASH_ALIASES[@]}"; do
    [[ ${BASH_ALIASES[$name]%% *} == "$cmd" ]] && set -- "$@" "$name"
  done
  complete "$@"
}

__load_cli_completion() {
  local expansion=${BASH_ALIASES[$1]:-${1##*/}}
  local cmd=${expansion%% *}
  [[ ${__cli_completers[$cmd]-} == __load_cli_completion ]] || return 1
  if [[ $cmd == git ]]; then
    # shellcheck source=/dev/null
    source "${HOMEBREW_PREFIX:-/usr}/share/bash-completion/completions/git"
  else
    # shellcheck source=/dev/null
    source <(command "$cmd" completion bash)
  fi

  local -a spec
  read -r -a spec <<<"$(complete -p "$cmd")"
  [[ ${spec[-3]} == -F && ${spec[-2]} != __load_cli_completion ]] || return 1
  __cli_completers[$cmd]=${spec[-2]}
  spec[-2]=__complete_cli
  __register_cli_completion "${spec[@]:1}"
  return 124
}

__complete_cli() {
  local expansion=${BASH_ALIASES[$1]-}
  if [[ -n $expansion ]]; then
    local -a prefix
    read -r -a prefix <<<"$expansion"
    COMP_LINE=$expansion${COMP_LINE:${#1}}
    ((COMP_POINT += ${#expansion} - ${#1}))
    COMP_WORDS=("${prefix[@]}" "${COMP_WORDS[@]:1}")
    ((COMP_CWORD += ${#prefix[@]} - 1))
    set -- "${prefix[0]}" "$2" "${COMP_WORDS[COMP_CWORD - 1]}"
  fi

  local fn=${__cli_completers[${1##*/}]-}
  [[ -n $fn ]] || return 1
  [[ $COMP_KEY == 90 ]] && local COMP_TYPE=37
  "$fn" "$@"
  if ((${#COMPREPLY[@]} == 0 && COMP_CWORD >= 2)) && [[ $2 == -* && ${COMP_WORDS[1]} != -* &&
    $__help_clis == *" $1 "* ]]; then
    mapfile -t COMPREPLY < <(compgen -W "$(__help_options "$1" "${COMP_WORDS[1]}")" -- "$2")
  fi
  __filter_completions
}

__filter_completions() {
  local choice
  [[ $COMP_KEY == 90 ]] && ((${#COMPREPLY[@]} > 1)) || return 0
  if choice=$(printf '%s\0' "${COMPREPLY[@]}" | fzf --read0 --prompt 'Complete > '); then
    COMPREPLY=("$choice")
  else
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

__complete_gcloud() {
  # shellcheck disable=SC2016
  mapfile -t -d $'\v' COMPREPLY < <("$HOME/dotfiles/gcp/run.sh" bash -c \
    '_ARGCOMPLETE=1 _ARGCOMPLETE_TRACE=static COMP_LINE=$1 COMP_POINT=${#1} gcloud 8>&1 >/dev/null' \
    _ "${COMP_LINE:0:COMP_POINT}" </dev/null 2>/dev/null)
  [[ ${COMPREPLY-} == *= ]] && compopt -o nospace
  return 0
}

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

__complete_gcp() {
  local cur prev cword i names name file has_name=false
  local -a words
  _get_comp_words_by_ref -n := cur prev words cword
  local group=${words[1]} action=${words[2]-}
  COMPREPLY=()
  if [[ $group == setup && $action == billing && ($prev == --export-target || $cur == --export-target=*) ]] ||
    [[ $cur != -* && ($cword:$group == 2:use || $cword:$group:$action == 3:target:@(copy|edit|rm)) ]]; then
    cur=${cur#--export-target=}
    for file in "$HOME"/.config/gcp/*.env; do
      [[ -f $file ]] || continue
      name=${file##*/}
      name=${name%.env}
      [[ $name =~ ^[a-z0-9][a-z0-9_-]*$ && $name == "$cur"* ]] && COMPREPLY+=("$name")
    done
    return 0
  fi
  if ((cword < 3)) || [[ $group != trigger || $action != @(show|run) || $cur == -* ]]; then
    __complete_command_help "$1" "$cur"
    return
  fi
  for ((i = 3; i < cword; i++)); do
    case ${words[i]} in
    --branch | --tag | --sha | --substitutions) ((i += 1)) ;;
    --*) ;;
    *) has_name=true ;;
    esac
  done
  ((i == cword)) || return 0
  if [[ $has_name == true ]]; then
    if [[ -z $cur && $action == run ]]; then
      __complete_command_help "$1" --
    fi
    return 0
  fi
  [[ -n ${GCP_TARGET:-} ]] || return 0
  names=$(cd "$HOME/dotfiles/gcp" && bash commands/cloudbuild.sh names "$action" </dev/null 2>/dev/null) || return 0
  while IFS= read -r name; do
    [[ -n $name && $name == "$cur"* ]] || continue
    COMPREPLY+=("$name")
  done <<<"$names"
}

if command -v gcp >/dev/null; then
  __cli_completers[gcp]=__complete_gcp
  __register_cli_completion -F __complete_cli gcp
fi

__complete_google_cloud_platform_delete() {
  local cur cword name uri
  local -a words choices
  COMPREPLY=()
  _get_comp_words_by_ref -n := cur words cword
  case $cword:${words[1]} in
  1:*) choices=(gcs-object gcs-prefix gcs-bucket project default-network artifacts pubsub secretmanager cloudrun) ;;
  2:gcs-object | 2:gcs-prefix | 2:gcs-bucket) choices=(gs://) ;;
  2:project | 2:default-network | 2:artifacts | 2:pubsub | 2:secretmanager | 2:cloudrun | 3:*)
    [[ $cur == -* ]] || return 0
    if ((cword == 3)); then
      uri=${words[2]#[\"\']}
      uri=${uri%[\"\']}
      case ${words[1]}:$uri in
      gcs-object:gs://?*/*[!/] | gcs-prefix:gs://?*/?*/) ;;
      gcs-bucket:*) [[ $uri =~ ^gs://[a-z0-9][a-z0-9._-]+[a-z0-9]/?$ ]] || return 0 ;;
      *) return 0 ;;
      esac
    fi
    [[ -n ${GCP_TARGET:-} ]] && choices=(--execute)
    ;;
  *) return 0 ;;
  esac
  [[ $cur == -* ]] && choices+=(--help -h)
  for name in "${choices[@]}"; do
    [[ $name == "$cur"* ]] && COMPREPLY+=("$name")
  done
  if [[ ${COMPREPLY-} == gs:// ]]; then
    __ltrim_colon_completions "$cur"
    compopt -o nospace
  fi
}
if command -v google_cloud_platform_delete >/dev/null; then
  __cli_completers[google_cloud_platform_delete]=__complete_google_cloud_platform_delete
  __register_cli_completion -F __complete_cli google_cloud_platform_delete
fi

if command -v fzf >/dev/null; then
  # CHEATS: Filter completion candidates with fzf
  bind '"\e[Z": complete'
fi
