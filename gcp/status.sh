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
    if grep -Fxq "$key" <<<"$keys"; then set+=("$key"); else missing+=("$key"); fi
  done
  if ((${#missing[@]} == 0)); then
    check "$label" "${set[*]} set"
    return 0
  elif ((${#set[@]} == 0)); then
    check "$label" "not set, needed by $needed_by"
  else
    check "$label" "${missing[*]} missing" "Edit $shown_file"
  fi
  return 1
}

check_target() {
  local details project keys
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
  if ! details=$(./config.sh status "$file"); then
    check Target "$GCP_TARGET, could not read $shown_file" "Run gcp edit-target $GCP_TARGET"
    return
  fi
  target=$GCP_TARGET
  check Target "$target"
  project=${details%%$'\n'*}
  keys=${details#"$project"}
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    check Project "$CLOUDSDK_CORE_PROJECT, from CLOUDSDK_CORE_PROJECT in this shell"
  elif [[ -n $project ]]; then
    check Project "$project"
  else
    check Project "project is not set" "Edit $shown_file"
  fi
  key_group "Cluster keys" "gcp gke and gke-network" gke.cluster gke.location && cluster=yes
  key_group "Cloud SQL keys" "the sql- tasks" location sql.instance
  key_group "MySQL keys" "the SQL clients" sql.user sql.password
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
