#!/usr/bin/env bash
set -euo pipefail

usage="usage: costs.sh [--month=YYYY-MM] [--limit=N]"
project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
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
