#!/usr/bin/env bash
set -euo pipefail

file=$(./target.sh "${GCP_TARGET:-}")
unset CLOUDSDK_CORE_PROJECT
if [[ ${usage_service:?} == resources ]]; then
  if [[ -n ${usage_dataset+x} ]]; then
    echo "Only gcp setup billing accepts --dataset." >&2
    exit 2
  fi
  exec ./run.sh bash -c 'gcloud services enable cloudasset.googleapis.com --project="${CLOUDSDK_CORE_PROJECT:?}"'
fi

table=$(./run.sh bash scripts/billing/export.sh "${usage_dataset-billing}" </dev/null)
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
