#!/usr/bin/env bash
set -euo pipefail

file=$(./target.sh "${GCP_TARGET:-}")
unset CLOUDSDK_CORE_PROJECT
if [[ ${usage_service:?} == resources ]]; then
  if [[ -n ${usage_dataset+x} || ${usage_create_location:-} == true || -n ${usage_location+x} ]]; then
    echo "Only gcp setup billing accepts --dataset, --create-location or a location." >&2
    exit 2
  fi
  exec ./run.sh bash -c 'gcloud services enable cloudasset.googleapis.com --project="${CLOUDSDK_CORE_PROJECT:?}"'
fi

if [[ ${usage_create_location:-} == true ]]; then
  exec ./run.sh bash scripts/billing/export.sh "${usage_dataset:-}" "${usage_location:-}"
elif [[ -n ${usage_location:-} ]]; then
  echo "Use --create-location $usage_location to create a dataset." >&2
  exit 2
fi
table=$(./run.sh bash scripts/billing/export.sh "${usage_dataset:-}" </dev/null)
if [[ ! $table =~ ^[a-z0-9-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+$ ]]; then
  echo "Unexpected billing table: $table" >&2
  exit 1
fi

file=$(realpath "$file")
umask 077
dir=$(mktemp -d "$file.XXXXXX")
tmp=$dir/target.toml
trap 'rm -f "$tmp"; rmdir "$dir"' EXIT
cat "$file" >"$tmp"
./config.sh status "$tmp" >/dev/null
MISE_TRUSTED_CONFIG_PATHS="$tmp" mise --no-config --quiet config set --file "$tmp" billing.table "$table"
./config.sh status "$tmp" >/dev/null
mv "$tmp" "$file"
echo "Saved billing.table in $file. Run gcp billing."
