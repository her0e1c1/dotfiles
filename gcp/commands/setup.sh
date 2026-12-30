#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../lib/target.sh"

fail() {
  echo "$1" >&2
  exit 2
}

usage() {
  case ${1-} in
  resources)
    echo 'Usage: gcp setup resources'
    echo 'Enable the Cloud Asset API on the selected project for gcp resources.'
    ;;
  billing)
    echo 'Usage: gcp setup billing [--dataset <dataset>] [--export-target <name>]'
    echo 'Create the BigQuery dataset if missing and save BILLING_TABLE on the selected target.'
    echo 'Use DATASET (default billing) or PROJECT.DATASET. Set LOCATION with gcp target edit.'
    echo 'With --export-target use DATASET alone. Both projects must share a billing account.'
    ;;
  *)
    cat <<'EOF'
Usage: gcp setup <command>

Commands:
  resources  Enable the Cloud Asset API
  billing    Prepare the BigQuery dataset for the detailed usage cost export
EOF
    ;;
  esac
}

service=${1-}
for arg; do
  if [[ $arg == -h || $arg == --help ]]; then
    usage "$service"
    exit 0
  fi
done
if [[ $service != resources && $service != billing ]]; then
  usage >&2
  exit 2
fi
shift

dataset=billing
unset export_target
while (($#)); do
  case $1 in
  --dataset | --export-target | --dataset=* | --export-target=*)
    [[ $service == billing ]] || fail "Only gcp setup billing accepts --dataset or --export-target."
    option=${1%%=*}
    if [[ $1 == *=* ]]; then
      value=${1#*=}
    else
      (($# >= 2)) && [[ $2 != -* ]] || fail "$option requires a value."
      shift
      value=$1
    fi
    if [[ $option == --dataset ]]; then
      dataset=$value
    else
      export_target=$value
    fi
    ;;
  *)
    usage "$service" >&2
    exit 2
    ;;
  esac
  shift
done

file=$(target_file "${GCP_TARGET:-}")
unset CLOUDSDK_CORE_PROJECT
if [[ $service == resources ]]; then
  exec ./run.sh bash -c 'gcloud services enable cloudasset.googleapis.com --project="${CLOUDSDK_CORE_PROJECT:?}"'
fi

location=
if [[ -n ${export_target+x} ]]; then
  [[ $dataset != *.* ]] || fail "With --export-target, use --dataset DATASET without a project ID."
  destination=$(target_file "$export_target")
  [[ -f $destination ]] || fail "Missing $destination. Create it with gcp target add $export_target."
  {
    IFS= read -r project
    IFS= read -r location
  } < <(python3 src/gcp_cli/target_env.py "$destination" GOOGLE_CLOUD_PROJECT LOCATION)
  [[ -n $project && -n $location ]] || fail "Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit $export_target."
  dataset=$project.$dataset
fi

table=$(./run.sh bash container/billing.sh export "$dataset" "$location" </dev/null)
if [[ ! $table =~ ^[a-z0-9-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+$ ]]; then
  echo "Unexpected billing table: $table" >&2
  exit 1
fi

tmp=$(mktemp "$file.XXXXXX")
trap 'rm -f "$tmp"' EXIT
awk '!/^[[:space:]]*(export[[:space:]]+)?BILLING_TABLE[[:space:]]*=/' "$file" >"$tmp"
echo "BILLING_TABLE=$table" >>"$tmp"
mv "$tmp" "$file"
echo "Saved BILLING_TABLE=$table in $file."
echo "Once the export table appears, run gcp billing."
