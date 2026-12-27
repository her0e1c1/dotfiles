#!/usr/bin/env bash
set -uo pipefail
cd "$(dirname "$0")" || exit

labels=() values=() fixes=()
check() {
  labels+=("$1")
  values+=("$2")
  fixes+=("${3-}")
}

key_group() {
  local label=$1 needed_by=$2 key set=() missing=()
  shift 2
  for key; do
    if [[ -n $(./target-env.sh "$target" printenv "$(tr '[:lower:]' '[:upper:]' <<<"$key")") ]]; then
      set+=("$key")
    else
      missing+=("$key")
    fi
  done
  if ((${#missing[@]} == 0)); then
    check "$label" "${set[*]} set"
    return 0
  elif ((${#set[@]} == 0)); then
    check "$label" "not set, which only $needed_by need"
  else
    check "$label" "${missing[*]} missing" "Edit $shown_file"
  fi
  return 1
}

check_target() {
  local project error
  if [[ -z ${GCP_TARGET:-} ]]; then
    if [[ -n $(find "$HOME/.config/gcp" -name '*.toml' 2>/dev/null) ]]; then
      check Target "none selected" "Run gcp_use"
    else
      check Target "none exists" "Run gcp add-target NAME --project PROJECT_ID, then gcp_use NAME"
    fi
    return
  fi
  if ! file=$(./target.sh "$GCP_TARGET" 2>/dev/null); then
    check Target "$GCP_TARGET is not a valid name" "Run gcp_use"
    return
  fi
  shown_file='~'${file#"$HOME"}
  if [[ ! -f $file ]]; then
    check Target "$GCP_TARGET, but $shown_file is missing" "Run gcp add-target $GCP_TARGET --project PROJECT_ID"
    return
  fi
  if ! project=$(./target-env.sh "$GCP_TARGET" printenv GOOGLE_CLOUD_PROJECT 2>&1); then
    error=${project//"$file"/$shown_file}
    error=${error//$'\n'/ }
    check Target "$GCP_TARGET, but ${error%.}" "Edit $shown_file"
    return
  fi
  target=$GCP_TARGET
  check Target "$target"
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    check Project "$CLOUDSDK_CORE_PROJECT, from CLOUDSDK_CORE_PROJECT in this shell"
  else
    check Project "$project"
  fi
  key_group "Cluster keys" "gcp gke and gke-network" cluster_name gke_location && cluster=yes
  key_group "Cloud SQL keys" "the sql- tasks" default_location instance_name
  key_group "MySQL keys" "the sql- tasks" mysql_user mysql_pwd
}

check_docker() {
  local containers errors probe account adc context services
  if ! containers=$(docker ps --format '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}'); then
    check Docker "unreachable, so the sign-in, kubectl and SQL services are unknown" "Start Docker"
    return
  fi
  errors=$(mktemp)
  if ! probe=$(GCP_TARGET='' env -u KUBECONFIG ./run.sh bash scripts/status/probe.sh "$target" </dev/null 2>"$errors"); then
    check Docker "running, but the gcloud container failed: $(tail -n 1 "$errors")"
    rm -f "$errors"
    return
  fi
  rm -f "$errors"
  check Docker running
  probe=$(tr -d '\r' <<<"$probe")
  account=$(sed -n 's/^account=//p' <<<"$probe")
  adc=$(sed -n 's/^adc=//p' <<<"$probe")
  context=$(sed -n 's/^context=//p' <<<"$probe")

  if [[ -n $account ]]; then
    check Sign-in "$account"
  else
    check Sign-in "nobody is signed in" "Run gcp login"
  fi
  if [[ $adc == yes ]]; then
    check ADC "application default credentials exist"
  else
    check ADC "no application default credentials, which the Cloud SQL proxy needs" "Run gcp login_adc"
  fi
  [[ -n $target ]] || return 0

  if [[ -n ${KUBECONFIG:-} ]]; then
    check kubectl "${context:-no context}, but KUBECONFIG is set, so kubectl stops" "Run unset KUBECONFIG"
  elif [[ -n $context ]]; then
    check kubectl "$context"
  elif [[ $cluster == yes ]]; then
    check kubectl "no context" "Run gcp gke"
  else
    check kubectl "no context"
  fi
  services=$(awk -v project="dev-gcp-$target" '$1 == project { print $2 }' <<<"$containers" | sort | paste -sd ' ' -)
  check "SQL services" "${services:-none running}"
}

target='' file='' shown_file='' cluster=''
check_target
check_docker

width=0
for label in "${labels[@]}"; do
  if ((${#label} > width)); then width=${#label}; fi
done
for i in "${!labels[@]}"; do
  if [[ -n ${fixes[i]} ]]; then
    printf '❌ %-*s  %s. %s\n' "$width" "${labels[i]}" "${values[i]}" "${fixes[i]}"
  else
    printf '   %-*s  %s\n' "$width" "${labels[i]}" "${values[i]}"
  fi
done
