#!/usr/bin/env bash
set -euo pipefail

project=${CLOUDSDK_CORE_PROJECT:?}
action=$1
dataset=${2:-billing}
if [[ $action == create && -z ${DEFAULT_LOCATION:-} ]]; then
  echo "DEFAULT_LOCATION is required to create a dataset. Run gcp target edit to set it in ~/.config/gcp/$GCP_TARGET.env." >&2
  exit 2
fi
if [[ ! $dataset =~ ^([a-z][a-z0-9-]*\.)?[A-Za-z0-9_]+$ ]]; then
  echo "Use --dataset DATASET or --dataset PROJECT.DATASET." >&2
  exit 2
fi
if [[ $dataset == *.* ]]; then
  project=${dataset%%.*}
  dataset=${dataset#*.}
fi

account=$(gcloud billing projects describe "$CLOUDSDK_CORE_PROJECT" --format='value(billingAccountName)')
account=${account#billingAccounts/}
if [[ ! $account =~ ^[A-Za-z0-9]{6}-[A-Za-z0-9]{6}-[A-Za-z0-9]{6}$ ]]; then
  echo "No billing account found for $CLOUDSDK_CORE_PROJECT." >&2
  exit 1
fi
echo "https://console.cloud.google.com/billing/$account/export" >&2
if [[ $action == create ]]; then
  bq --location="$DEFAULT_LOCATION" mk --dataset "$project:$dataset"
  echo "Enable Detailed usage cost for $project.$dataset in the Cloud Billing console."
  echo "Once the table appears, run gcp setup billing --dataset $project.$dataset."
  exit 0
fi
table=gcp_billing_export_resource_v1_${account//-/_}
if ! result=$(bq show "$project:$dataset.$table"); then
  cat >&2 <<MSG
$result
Could not read $project.$dataset.$table. Check access and the detailed usage cost export.
If already enabled, use its destination with gcp setup billing --dataset PROJECT.DATASET.
Otherwise select $project.$dataset for Detailed usage cost and save.
To create the dataset first, run gcp setup billing --dataset $project.$dataset --create.
Once the table appears, run gcp setup billing --dataset $project.$dataset.
MSG
  exit 1
fi
echo "$project.$dataset.$table"
