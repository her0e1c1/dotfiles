#!/usr/bin/env bash
set -uo pipefail
source "$(dirname "$0")/../lib/target.sh" || exit

if (($#)); then
  case "$1" in
  -h | --help)
    echo 'Usage: gcp status'
    echo 'Show the target, project, keys, sign-in and kubectl context, with fixes for missing settings.'
    echo 'Returns success whenever it prints the report.'
    exit 0
    ;;
  *)
    echo 'Usage: gcp status' >&2
    exit 2
    ;;
  esac
fi

rows=()
label_width=0
check() {
  local label=$1 value=$2 fix=${3-}
  if ((${#label} > label_width)); then
    label_width=${#label}
  fi
  if [[ -n $fix ]]; then
    rows+=("❌" "$label" "$value. $fix")
  else
    rows+=("  " "$label" "$value")
  fi
}

check_keys() {
  local label=$1 needed_by=$2 key present=() missing=()
  shift 2
  for key; do
    if [[ " $keys " == *" $key "* ]]; then
      present+=("$key")
    else
      missing+=("$key")
    fi
  done
  if ((${#missing[@]} == 0)); then
    check "$label" "${present[*]} set"
    return 0
  elif ((${#present[@]} == 0)) || [[ ${present[*]} == LOCATION ]]; then
    check "$label" "not set, which only $needed_by need"
  else
    check "$label" "${missing[*]} missing" "Edit $shown_file"
  fi
  return 1
}

check_target() {
  local file project keys
  if [[ -z ${GCP_TARGET:-} ]]; then
    if [[ -n $(find "$HOME/.config/gcp" -name '*.env' 2>/dev/null) ]]; then
      check Target "none selected" "Run gcp use"
    else
      check Target "none exists" "Run gcp target add"
    fi
    return
  fi
  if ! file=$(target_file "$GCP_TARGET" 2>/dev/null); then
    check Target "$GCP_TARGET is not a valid name" "Run gcp use"
    return
  fi
  shown_file="~${file#"$HOME"}"
  if [[ ! -f $file ]]; then
    check Target "$GCP_TARGET, but $shown_file is missing" "Run gcp target add $GCP_TARGET"
    return
  fi
  target=$GCP_TARGET
  check Target "$target"
  {
    IFS= read -r project
    IFS= read -r keys
  } < <(python3 src/gcp_cli/target_env.py "$file" GOOGLE_CLOUD_PROJECT --keys)
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    check Project "$CLOUDSDK_CORE_PROJECT, from CLOUDSDK_CORE_PROJECT in this shell"
  elif [[ -n $project ]]; then
    check Project "$project"
  else
    check Project "GOOGLE_CLOUD_PROJECT is not set" "Edit $shown_file"
  fi
  check_keys "Cluster keys" "gcp gke auth and gcp gke network" CLUSTER_NAME LOCATION && cluster=yes
  check_keys "Cloud SQL keys" "gcp sql commands" LOCATION INSTANCE_NAME
  check_keys "MySQL keys" "gcp sql commands" MYSQL_USER MYSQL_PWD
}

check_credentials() {
  local account adc
  account=$(sed -n 's/^account=//p' <<<"$1")
  adc=$(sed -n 's/^adc=//p' <<<"$1")
  if [[ -n $account ]]; then
    check Sign-in "$account"
  else
    check Sign-in "nobody is signed in" "Run gcp login"
  fi
  if [[ $adc == yes ]]; then
    check ADC "application default credentials exist"
  else
    check ADC "no application default credentials, which the Cloud SQL proxy needs" "Run gcp login --adc-only"
  fi
}

check_kubectl() {
  local context
  context=$(sed -n 's/^context=//p' <<<"$1")
  if [[ -n ${KUBECONFIG:-} ]]; then
    check kubectl "${context:-no context}, but KUBECONFIG is set, so kubectl stops" "Run unset KUBECONFIG"
  elif [[ -n $context ]]; then
    check kubectl "$context"
  elif [[ $cluster == yes ]]; then
    check kubectl "no context" "Run gcp gke auth"
  else
    check kubectl "no context"
  fi
}

check_docker() {
  local containers errors probe services
  if ! containers=$(docker ps --format '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}'); then
    check Docker "unreachable, so the sign-in, kubectl and SQL services are unknown" "Start Docker"
    return
  fi
  errors=$(mktemp)
  if ! probe=$(GCP_TARGET='' env -u KUBECONFIG ./run.sh bash container/status.sh "$target" </dev/null 2>"$errors"); then
    check Docker "running, but the gcloud container failed: $(tail -n 1 "$errors")"
    rm -f "$errors"
    return
  fi
  rm -f "$errors"
  check Docker running
  probe=$(tr -d '\r' <<<"$probe")
  check_credentials "$probe"
  [[ -n $target ]] || return 0

  check_kubectl "$probe"
  services=$(awk -v project="dev-gcp-$target" '$1 == project { print $2 }' <<<"$containers" | sort | paste -sd ' ' -)
  check "SQL services" "${services:-none running}"
}

target='' cluster=''
check_target
check_docker
printf "%s %-${label_width}s  %s\n" "${rows[@]}"
