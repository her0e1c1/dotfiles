# shellcheck shell=bash

_my_env_cloud() {
  local target=${GCP_TARGET-} project=${CLOUDSDK_CORE_PROJECT-} environment context
  local file="$HOME/.config/gcp/$target.env"
  if [[ -n $target && ! $target =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
    printf 'GCP      invalid target\nkubectl  blocked (invalid target)\n'
    return
  elif [[ -n $target && ! -f $file ]]; then
    printf 'GCP      %s (missing target file)\nkubectl  blocked (missing target file)\n' "$target"
    return
  fi

  # Read only the two display fields. Target files can also contain passwords.
  printf 'GCP      target=%s' "${target:-none}"
  if [[ -n $target ]]; then
    environment=$(sed -n 's/^ENVIRONMENT=//p' "$file" 2>/dev/null | tail -n 1)
    case $environment in
    dev | stg | staging | pro | prd | prod | production) printf ' env=%s' "$environment" ;;
    '') ;;
    *) printf ' env=unknown' ;;
    esac
  fi
  if [[ -n $project ]]; then
    printf ' project=%s (CLOUDSDK_CORE_PROJECT)\n' "$project"
  elif [[ -n $target ]]; then
    project=$(sed -nE "s/^[[:space:]]*(export[[:space:]]+)?GOOGLE_CLOUD_PROJECT[[:space:]]*=[[:space:]]*[\"']*([^\"'[:space:]]*).*/\\2/p" "$file" 2>/dev/null | tail -n 1)
    printf ' project=%s\n' "${project:-unset}"
  elif [[ -n ${CLOUDSDK_ACTIVE_CONFIG_NAME-} ]]; then
    printf ' config=%s\n' "$CLOUDSDK_ACTIVE_CONFIG_NAME"
  else
    printf ' project=none\n'
  fi

  # The launcher uses a per-target kubeconfig in Docker and consumes stdin.
  if [[ -n ${KUBECONFIG-} ]]; then
    context='blocked (KUBECONFIG set)'
  elif [[ -z $target ]]; then
    context='no target'
  elif [[ -z $project ]]; then
    context='blocked (project unset)'
  else
    context=$(kubectl config current-context </dev/null 2>/dev/null) || context=unavailable
  fi
  printf 'kubectl  %s\n' "${context:-unavailable}"
}

_my_env() {
  if (($#)); then
    echo "Usage: my env" >&2
    return 2
  fi
  local configs root branch context
  # The tabular output truncates paths and can include tool settings.
  if ! configs=$(mise config ls --json 2>/dev/null) ||
    ! configs=$(jq -er 'map(.path) | join(", ")' <<<"$configs" 2>/dev/null); then
    configs=unavailable
  fi
  printf 'mise     %s\n' "${configs:-none}"
  if ! command -v git >/dev/null; then
    printf 'Git      unavailable\n'
  elif root=$(git_repository_root 2>/dev/null); then
    branch=$(git branch --show-current 2>/dev/null) || branch=unavailable
    if [[ -z $branch ]]; then
      branch="detached $(git rev-parse --short HEAD 2>/dev/null)"
    fi
    printf 'Git      %s (%s)\n' "$root" "$branch"
  else
    printf 'Git      no worktree\n'
  fi
  # A host URI can contain credentials. An explicit context takes precedence.
  if [[ -n ${DOCKER_HOST-} && -z ${DOCKER_CONTEXT-} ]]; then
    context='DOCKER_HOST override'
  else
    context=$(docker context show 2>/dev/null) || context=unavailable
  fi
  printf 'Docker   %s\n' "${context:-unavailable}"
  _my_env_cloud
}
