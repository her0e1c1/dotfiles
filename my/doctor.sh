# shellcheck shell=bash

_my_doctor() {
  if (($#)); then
    echo "Usage: my doctor" >&2
    return 2
  fi
  local failed=0 key
  echo "Current shell"
  if [[ $__PROFILE_LOADED != 1 ]]; then
    echo "❌ Shell profile stopped before the end"
    failed=1
  fi
  if ! command -v fzf >/dev/null; then
    echo "❌ fzf is missing from PATH"
    failed=1
  fi
  if ! command -v pbcopy >/dev/null && ! command -v clip.exe >/dev/null; then
    echo "❌ Clipboard unavailable: pbcopy or clip.exe required"
    failed=1
  fi
  for key in user.name user.email; do
    if [[ -z $(git config --global --includes "$key") ]]; then
      echo "❌ Missing global Git $key"
      failed=1
    fi
  done
  if ((failed == 0)); then
    echo "✅ Profile, fzf, clipboard command and Git identity available"
  fi

  echo "Dotfiles installation"
  if ! command -v mise >/dev/null; then
    echo "❌ mise is missing from PATH"
    return 1
  fi
  mise -C "$HOME/dotfiles" run doctor || return
  return "$failed"
}
