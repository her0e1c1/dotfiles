#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../target-value.sh"

fail() {
  echo "$1" >&2
  exit 2
}

file=$(./target.sh "${GCP_TARGET:-}")
unset CLOUDSDK_CORE_PROJECT
if [[ ${usage_service:?} == resources ]]; then
  [[ -z ${usage_dataset+x}${usage_export_target+x} ]] || fail "Only gcp setup billing accepts --dataset or --export-target."
  exec ./run.sh bash -c 'gcloud services enable cloudasset.googleapis.com --project="${CLOUDSDK_CORE_PROJECT:?}"'
fi

dataset=${usage_dataset-billing}
location=
if [[ -n ${usage_export_target+x} ]]; then
  [[ $dataset != *.* ]] || fail "With --export-target, use --dataset DATASET without a project ID."
  destination=$(./target.sh "$usage_export_target")
  [[ -f $destination ]] || fail "Missing $destination. Create it with gcp target add $usage_export_target."
  project=$(target_value "$destination" GOOGLE_CLOUD_PROJECT)
  location=$(target_value "$destination" DEFAULT_LOCATION)
  [[ -n $project && -n $location ]] || fail "Set GOOGLE_CLOUD_PROJECT and DEFAULT_LOCATION with gcp target edit $usage_export_target."
  dataset=$project.$dataset
fi

table=$(./run.sh bash scripts/billing/export.sh "$dataset" "$location" </dev/null)
if [[ ! $table =~ ^[a-z0-9-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+$ ]]; then
  echo "Unexpected billing table: $table" >&2
  exit 1
fi

tmp=$(mktemp "$file.XXXXXX")
trap 'rm -f "$tmp"' EXIT
awk -v table="$table" '
  /^[[:space:]]*(export[[:space:]]+)?BILLING_TABLE[[:space:]]*=/ { next }
  { print }
  END { print "BILLING_TABLE=" table }
' "$file" >"$tmp"
mv "$tmp" "$file"
echo "Saved BILLING_TABLE=$table in $file."
echo "Once the export table appears, run gcp billing."
