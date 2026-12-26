#!/usr/bin/env bash

set -euo pipefail

extensions=(github/gh-stack github/gh-pr-artifact)

if ! command -v gh >/dev/null || ! gh auth status --hostname github.com >/dev/null 2>&1; then
  printf 'Skipping GitHub CLI extensions: gh is missing or not logged in\n' >&2
  exit 0
fi

installed=$(gh extension list)

case ${1:-} in
install)
  for extension in "${extensions[@]}"; do
    grep -qF "$extension" <<<"$installed" || gh extension install "$extension"
  done
  ;;
upgrade)
  gh extension upgrade --all
  ;;
check)
  for extension in "${extensions[@]}"; do
    grep -qF "$extension" <<<"$installed"
  done
  ;;
*)
  printf 'Usage: gh-extensions.sh install|upgrade|check\n' >&2
  exit 2
  ;;
esac
