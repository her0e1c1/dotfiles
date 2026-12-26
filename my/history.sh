# shellcheck shell=bash

_my_switch_branch() {
  local selected=$1 worktree
  # Recheck ownership after fzf closes. Another pane may have switched branches.
  worktree=$(git for-each-ref --format='%(worktreepath)' "refs/heads/$selected") || return
  if [[ -n $worktree ]]; then
    cdls "$worktree"
  else
    git switch --no-guess -- "$selected"
  fi
}

_my_go() {
  local selected
  selected=$(python3 "${BASH_SOURCE[0]%/*}/history.py" go "$MYDIRS_HISTORY" "$RECENT_FILES" "$@") || return
  case ${selected%% *} in
  '[file]') open_file "${selected#* }" ;;
  '[branch]') _my_switch_branch "${selected#* }" ;;
  '[dir]' | '[repo]') cdls "${selected#* }" ;;
  *) return 1 ;;
  esac
}

_my_history() {
  # Keep the spelling the user typed in $1 for diagnostics.
  local kind=$1 file selected actions="^(edit|list|copy|delete|clean)$"
  shift
  if [[ $kind == dh && ${2-} == list && ${3-} == --repo ]]; then
    kind=rh
    set -- rh list "${@:4}"
  fi
  case $kind in
  ch) file=${HISTFILE-} ;;
  dh) file=$MYDIRS_HISTORY ;;
  fh) file=$RECENT_FILES ;;
  bh)
    file=$PWD
    actions="^(list|copy|switch)$"
    ;;
  rh)
    file=$MYDIRS_HISTORY
    actions="^(list|cd|copy)$"
    ;;
  *) return 2 ;;
  esac
  if [[ ($kind == rh || $kind == bh) && $# == 1 ]]; then
    set -- "$1" list
  fi
  if [[ $kind == fh && ${2-} == open ]]; then
    pick_recent_file "${@:3}"
    return
  fi
  if [[ ! ${2-} =~ $actions ||
    ($2 =~ ^(edit|clean)$ && $# != 2) ]]; then
    _my_usage
    return
  fi
  if [[ $kind == ch && -z $file ]]; then
    echo "my $1 $2: HISTFILE is empty or unset" >&2
    return 1
  fi
  local -a helper=(python3 "${BASH_SOURCE[0]%/*}/history.py" "$kind" "$file")
  case $2 in
  edit) "$EDITOR" "$file" ;;
  clean)
    if [[ $kind != ch ]]; then
      [[ -f $file ]] || return 0
      rewrite_history "$kind" "$file"
      return
    fi
    # Save this invocation first so older copies of it are removed too.
    history -a || return
    "${helper[@]}" clean
    ;;
  switch)
    selected=$("${helper[@]}" "${@:2}") || return
    _my_switch_branch "$selected"
    ;;
  cd)
    selected=$("${helper[@]}" cd "${@:3}") || return
    cdls "$selected"
    ;;
  copy)
    # Cancelling fzf must leave the clipboard alone.
    selected=$("${helper[@]}" "${@:2}") || return
    # shellcheck disable=SC2119
    printf '%s' "$selected" | copy
    ;;
  *) "${helper[@]}" "${@:2}" ;;
  esac
}
