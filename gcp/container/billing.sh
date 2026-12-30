#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../lib/region.sh"

project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"

setup_export() {
  local dataset=$1 location account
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
}

show_costs() {
  local usage='Usage: gcp billing [--month YYYY-MM] [--limit N]'
  local arg table month limit invoice_month sql status
  table="${BILLING_TABLE:-}"
  month=
  limit=50

  for arg in "$@"; do
    case "$arg" in
    --month=*) month=${arg#*=} ;;
    --limit=*) limit=${arg#*=} ;;
    *)
      echo "$usage" >&2
      exit 2
      ;;
    esac
  done

  if [[ -z "$table" ]]; then
    echo "BILLING_TABLE is required. Run gcp setup billing." >&2
    exit 2
  fi
  if [[ ! "$table" =~ ^[A-Za-z0-9.:-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+$ ]]; then
    echo "BILLING_TABLE=$table is not a detailed usage cost table, such as project.dataset.gcp_billing_export_resource_v1_XXXXXX_XXXXXX_XXXXXX." >&2
    exit 2
  fi
  if [[ -n "$month" && ! "$month" =~ ^[0-9]{4}-(0[1-9]|1[0-2])$ ]]; then
    echo "--month takes an invoice month such as 2026-12. $usage" >&2
    exit 2
  fi
  if [[ ! "$limit" =~ ^[1-9][0-9]{0,5}$ ]]; then
    echo "--limit takes a whole number from 1 to 999999. $usage" >&2
    exit 2
  fi

  invoice_month="IF(@month = '', FORMAT_DATE('%Y%m', CURRENT_DATE('America/Los_Angeles')), @month)"
  sql="
SELECT * FROM (
  SELECT
    ROUND(SUM(cost) + SUM(IFNULL((SELECT SUM(c.amount) FROM UNNEST(credits) AS c), 0)), 2) AS cost,
    currency,
    service.description AS service,
    COALESCE(resource.name, resource.global_name, '-') AS resource
  FROM \`$table\`
  WHERE project.id = @project
    AND invoice.month = $invoice_month
    AND _PARTITIONTIME >= TIMESTAMP(DATE_SUB(PARSE_DATE('%Y%m', $invoice_month), INTERVAL 7 DAY))
  GROUP BY 2, 3, 4
)
WHERE cost > 0
ORDER BY cost DESC
LIMIT @limit
"

  bq --project_id="$project" --format=pretty query \
    --use_legacy_sql=false \
    --max_rows="$limit" \
    --parameter="project::$project" \
    --parameter="month::${month/-/}" \
    --parameter="limit:INT64:$limit" \
    "$sql" || {
      status=$?
      echo "Check that Cloud Billing exports Detailed usage cost to ${table%.*} and that you can read $table." >&2
      exit "$status"
    }
}

case $1 in
export) setup_export "${@:2}" ;;
costs) show_costs "${@:2}" ;;
*) exit 2 ;;
esac
