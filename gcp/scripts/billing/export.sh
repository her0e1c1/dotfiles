#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../../target-value.sh"

project=${CLOUDSDK_CORE_PROJECT:?}
dataset=$1
location=${2:-${LOCATION:-}}
if [[ -z $location ]]; then
  echo "LOCATION is required for billing setup. Run gcp target edit to set it in ~/.config/gcp/$GCP_TARGET.env." >&2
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
bq --location="$(region_for_location "$location")" mk --dataset --force "$project:$dataset" >&2
echo "Enable Detailed usage cost for $project.$dataset in the Cloud Billing console." >&2
echo "$project.$dataset.gcp_billing_export_resource_v1_${account//-/_}"
