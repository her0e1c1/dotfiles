#!/usr/bin/env bash
# Report what the Google Cloud commands of this shell act on, and how to fix each missing piece.
# The host reads the target file and Docker. One container reads the sign-in and the kubeconfig.
# It prints the project and the environment but no other value of the target file, so no password,
# and no token.
# It exits 0 whenever it prints the report, whatever the report finds.
set -uo pipefail
cd "$(dirname "$0")" || exit

# The report is a list of checks. Each has a label, a value, and a fix, which is empty when nothing
# is missing.
labels=() values=() fixes=()
check() {
  labels+=("$1")
  values+=("$2")
  fixes+=("${3-}")
}

# Prints the last value of key $1 in the target file without its quotes, as Compose reads it.
value() {
  sed -nE "s/^[[:space:]]*(export[[:space:]]+)?$1[[:space:]]*=[[:space:]]*//p" "$file" | tail -n 1 |
    sed -E "s/[[:space:]]+#.*//; s/^\"(.*)\"\$/\\1/; s/^'(.*)'\$/\\1/"
}

# Checks an optional group of keys by name only. All of them unset is fine, as only $2 need them.
# Returns 0 when all of them are set.
key_group() {
  local label=$1 needed_by=$2 key set=() missing=()
  shift 2
  for key; do
    if [[ -n $(value "$key") ]]; then set+=("$key"); else missing+=("$key"); fi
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
  local project environment
  if [[ -z ${GCP_TARGET:-} ]]; then
    if [[ -n $(find "$HOME/.config/gcp" -name '*.env' 2>/dev/null) ]]; then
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
  target=$GCP_TARGET
  check Target "$target"
  project=$(value GOOGLE_CLOUD_PROJECT)
  if [[ -n ${CLOUDSDK_CORE_PROJECT:-} ]]; then
    check Project "$CLOUDSDK_CORE_PROJECT, from CLOUDSDK_CORE_PROJECT in this shell"
  elif [[ -n $project ]]; then
    check Project "$project"
  else
    check Project "GOOGLE_CLOUD_PROJECT is not set" "Edit $shown_file"
  fi
  # The prompt in home/.config/shell/profile reads the key in the same way. value would accept quotes.
  environment=$(sed -n 's/^ENVIRONMENT=//p' "$file" | tail -n 1)
  case $environment in
  dev | stg | staging | pro | prd | prod | production) check Environment "$environment" ;;
  '') check Environment "not set" ;;
  *) check Environment "ENVIRONMENT is not dev, stg, staging, pro, prd, prod or production" "Edit $shown_file" ;;
  esac
  key_group "Cluster keys" "gcp gke and gke-network" CLUSTER_NAME GKE_LOCATION && cluster=yes
  key_group "Cloud SQL keys" "the sql- tasks" DEFAULT_LOCATION INSTANCE_NAME
  key_group "MySQL keys" "the sql- tasks" MYSQL_USER MYSQL_PWD
}

# The sign-in, the credentials and the kubeconfigs are in Docker volumes.
check_docker() {
  local containers errors probe account adc context services
  # Docker's own error goes to stderr and says why it is unreachable.
  if ! containers=$(docker ps --format '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}'); then
    check Docker "unreachable, so the sign-in, kubectl and SQL services are unknown" "Start Docker"
    return
  fi
  # The launcher without a target needs no target file, so the probe runs in every state. The probe
  # names the kubeconfig of the target itself, and the container cannot read a host KUBECONFIG.
  errors=$(mktemp)
  if ! probe=$(GCP_TARGET='' env -u KUBECONFIG ./run.sh bash scripts/status/probe.sh "$target" </dev/null 2>"$errors"); then
    check Docker "running, but the gcloud container failed: $(tail -n 1 "$errors")"
    rm -f "$errors"
    return
  fi
  rm -f "$errors"
  check Docker running
  # A terminal makes Compose end each line with CR.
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
