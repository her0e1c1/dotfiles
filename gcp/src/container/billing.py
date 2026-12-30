#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import os
import re
import subprocess
import sys

from common import check, required
from region import region_for_location


def setup_export(project: str, dataset: str, location: str) -> None:
    location = location or os.getenv("LOCATION", "")
    if not location:
        target = os.getenv("GCP_TARGET", "")
        print(
            f"LOCATION is required for billing setup. Run gcp target edit to set it in ~/.config/gcp/{target}.env.",
            file=sys.stderr,
        )
        raise SystemExit(2)
    if not re.fullmatch(r"([a-z][a-z0-9-]*\.)?[A-Za-z0-9_]+", dataset):
        print("Use --dataset DATASET or --dataset PROJECT.DATASET.", file=sys.stderr)
        raise SystemExit(2)
    destination = dataset if "." in dataset else f"{project}.{dataset}"

    result = subprocess.run(
        [
            "gcloud",
            "billing",
            "projects",
            "describe",
            project,
            "--format=value(billingAccountName)",
        ],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    check(result)
    account = result.stdout.rstrip("\n").removeprefix("billingAccounts/")
    if not re.fullmatch(r"[A-Za-z0-9]{6}(-[A-Za-z0-9]{6}){2}", account):
        raise SystemExit(f"No billing account found for {project}.")
    print(f"https://console.cloud.google.com/billing/{account}/export", file=sys.stderr)
    check(
        subprocess.run(
            [
                "bq",
                f"--location={region_for_location(location)}",
                "mk",
                "--dataset",
                "--force",
                destination.replace(".", ":"),
            ],
            check=False,
            stdout=sys.stderr,
        )
    )
    print(
        f"Enable Detailed usage cost for {destination} in the Cloud Billing console.",
        file=sys.stderr,
    )
    print(f"{destination}.gcp_billing_export_resource_v1_{account.replace('-', '_')}")


def query(table: str) -> str:
    invoice_month = "IF(@month = '', FORMAT_DATE('%Y%m', CURRENT_DATE('America/Los_Angeles')), @month)"
    return f"""
SELECT * FROM (
  SELECT
    ROUND(SUM(cost) + SUM(IFNULL((SELECT SUM(c.amount) FROM UNNEST(credits) AS c), 0)), 2) AS cost,
    currency,
    service.description AS service,
    COALESCE(resource.name, resource.global_name, '-') AS resource
  FROM `{table}`
  WHERE project.id = @project
    AND invoice.month = {invoice_month}
    AND _PARTITIONTIME >= TIMESTAMP(DATE_SUB(PARSE_DATE('%Y%m', {invoice_month}), INTERVAL 7 DAY))
  GROUP BY 2, 3, 4
)
WHERE cost > 0
ORDER BY cost DESC
LIMIT @limit
"""


def show_costs(project: str, args: list[str]) -> None:
    usage = "Usage: gcp billing [--month YYYY-MM] [--limit N]"
    month = ""
    limit = "50"
    for arg in args:
        if arg.startswith("--month="):
            month = arg.removeprefix("--month=")
        elif arg.startswith("--limit="):
            limit = arg.removeprefix("--limit=")
        else:
            print(usage, file=sys.stderr)
            raise SystemExit(2)

    table = os.getenv("BILLING_TABLE", "")
    if not table:
        print("BILLING_TABLE is required. Run gcp setup billing.", file=sys.stderr)
        raise SystemExit(2)
    if not re.fullmatch(
        r"[A-Za-z0-9.:-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+",
        table,
    ):
        print(
            f"BILLING_TABLE={table} is not a detailed usage cost table, such as project.dataset.gcp_billing_export_resource_v1_XXXXXX_XXXXXX_XXXXXX.",
            file=sys.stderr,
        )
        raise SystemExit(2)
    if month and not re.fullmatch(r"[0-9]{4}-(0[1-9]|1[0-2])", month):
        print(
            f"--month takes an invoice month such as 2026-12. {usage}", file=sys.stderr
        )
        raise SystemExit(2)
    if not re.fullmatch(r"[1-9][0-9]{0,5}", limit):
        print(
            f"--limit takes a whole number from 1 to 999999. {usage}", file=sys.stderr
        )
        raise SystemExit(2)
    result = subprocess.run(
        [
            "bq",
            f"--project_id={project}",
            "--format=pretty",
            "query",
            "--use_legacy_sql=false",
            f"--max_rows={limit}",
            f"--parameter=project::{project}",
            f"--parameter=month::{month.replace('-', '')}",
            f"--parameter=limit:INT64:{limit}",
            query(table),
        ],
        check=False,
    )
    if result.returncode:
        print(
            f"Check that Cloud Billing exports Detailed usage cost to {table.rpartition('.')[0]} and that you can read {table}.",
            file=sys.stderr,
        )
    check(result)


if __name__ == "__main__":
    project = required("CLOUDSDK_CORE_PROJECT")
    args = sys.argv[1:]
    if args[:1] == ["export"] and len(args) in (2, 3):
        setup_export(project, args[1], args[2] if len(args) == 3 else "")
    elif args[:1] == ["costs"]:
        show_costs(project, args[1:])
    else:
        raise SystemExit(2)
