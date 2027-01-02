__path_first "$HOME/dotfiles/gcp/bin"

# CHEATS: GCP commands. `gcp use` picks by name, project, location or cluster
gcp() {
  if [[ ${1-} != use ]]; then
    command gcp "$@"
    return
  fi
  local name
  name=$(command gcp "$@") || return
  local LC_ALL=C
  if [[ $name =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
    export GCP_TARGET="$name"
    echo "GCP_TARGET=$GCP_TARGET"
  elif [[ -n $name ]]; then
    printf '%s\n' "$name"
  elif [[ ${2-} == --unset ]]; then
    unset GCP_TARGET
    echo "GCP_TARGET is unset"
  fi
}
