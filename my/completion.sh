# shellcheck shell=bash

__complete_my() {
  COMPREPLY=()
  local -a choices=()
  if [[ $COMP_CWORD == 1 ]]; then
    choices=(command_history ch directory_history dh file_history fh repository_history rh branch_history bh port pt ip env doctor go)
  elif [[ ${COMP_WORDS[1]} == ip && $COMP_CWORD == 2 ]]; then
    choices=(local global)
  elif [[ ${COMP_WORDS[1]} =~ ^(port|pt)$ ]]; then
    if [[ $COMP_CWORD == 2 ]]; then
      choices=(list kill find open info cd pick)
    elif [[ $COMP_CWORD == 3 && ${COMP_WORDS[2]} == pick ]]; then
      choices=(info open cd)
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
