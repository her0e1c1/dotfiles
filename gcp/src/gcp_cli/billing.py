import json
import os
import re
import subprocess
import sys
from datetime import datetime

from gcp_cli.compose import cloud, output, run, settings
from gcp_cli.runner import fail
from gcp_cli.target import region_for_location, target_file

EXPORT_TABLE = re.compile(
    r"[A-Za-z0-9.:-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+"
)


def check_export(table: str) -> str | None:
    project, dataset, name = table.rsplit(".", 2)
    result = subprocess.run(
        cloud("bq", "--format=json", "show", f"{project}:{dataset}.{name}"),
        stdin=subprocess.DEVNULL,
        check=False,
        capture_output=True,
        text=True,
    )
    if result.returncode == 0:
        return result.stdout
    message = (result.stdout + result.stderr).strip()
    if "Not found: Table" not in message:
        fail(
            f"{message}\nCould not check {table}. Check dataset access.",
            result.returncode,
        )
    account = name.removeprefix("gcp_billing_export_resource_v1_").replace("_", "-")
    print(
        f"Export table not found: {table}\n"
        f"Enable Detailed usage cost for {project}.{dataset} in the Cloud Billing console:\n"
        f"https://console.cloud.google.com/billing/{account}/export\n"
        "If already enabled, wait for the first export, then run gcp billing again.",
        file=sys.stderr,
    )
    return None


def setup_export(dataset: str | None, location: str) -> tuple[str, bool]:
    values = settings(
        "CLOUDSDK_CORE_PROJECT", "LOCATION", "GCP_TARGET", "BILLING_TABLE"
    )
    project = values["CLOUDSDK_CORE_PROJECT"]
    if not project:
        fail("Choose a target with gcp use.")
    if dataset is None:
        saved = EXPORT_TABLE.fullmatch(values["BILLING_TABLE"])
        if saved:
            return saved[0], False
        dataset = "billing"
    location = location or values["LOCATION"]
    if not location:
        fail(
            "LOCATION is required for billing setup. Run gcp target edit to set it in "
            f"~/.config/gcp/{values['GCP_TARGET']}.env."
        )
    if not re.fullmatch(r"(?:[a-z][a-z0-9-]*\.)?[A-Za-z0-9_]+", dataset):
        fail("Use --dataset DATASET or --dataset PROJECT.DATASET.")
    destination, _, name = dataset.rpartition(".")
    destination = destination or project
    account = output(
        "gcloud",
        "billing",
        "projects",
        "describe",
        project,
        "--format=value(billingAccountName)",
    ).removeprefix("billingAccounts/")
    if not re.fullmatch(r"[A-Za-z0-9]{6}(?:-[A-Za-z0-9]{6}){2}", account):
        fail(f"No billing account found for {project}.", 1)
    command = cloud(
        "bq",
        f"--location={region_for_location(location)}",
        "mk",
        "--dataset",
        "--force",
        f"{destination}:{name}",
    )
    try:
        subprocess.run(command, stdin=subprocess.DEVNULL, stdout=sys.stderr, check=True)
    except subprocess.CalledProcessError:
        print(
            f"https://console.cloud.google.com/billing/{account}/export",
            file=sys.stderr,
        )
        raise
    return (
        f"{destination}.{name}.gcp_billing_export_resource_v1_{account.replace('-', '_')}",
        True,
    )


def billing_settings() -> tuple[str, str]:
    values = settings("CLOUDSDK_CORE_PROJECT", "BILLING_TABLE")
    project = values["CLOUDSDK_CORE_PROJECT"]
    if not project:
        fail("Choose a target with gcp use.")
    table = values["BILLING_TABLE"]
    if not table:
        fail("BILLING_TABLE is required. Run gcp setup billing.")
    if not EXPORT_TABLE.fullmatch(table):
        fail(
            f"BILLING_TABLE={table} is not a detailed usage cost table, such as "
            "project.dataset.gcp_billing_export_resource_v1_XXXXXX_XXXXXX_XXXXXX. Run gcp target edit."
        )
    return project, table


def doctor() -> None:
    """Check the billing export table and show its last modification in local time.

    This reads BigQuery metadata only. A table can remain after export is disabled.
    """
    target_file(os.getenv("GCP_TARGET", ""))
    _, table = billing_settings()
    metadata = check_export(table)
    if metadata is None:
        raise SystemExit(1)
    try:
        milliseconds = int(json.loads(metadata)["lastModifiedTime"])
        modified = datetime.fromtimestamp(milliseconds / 1000).astimezone()
    except (KeyError, TypeError, ValueError, OverflowError, OSError):
        fail(f"Could not read lastModifiedTime for {table}.", 1)
    print("✅ Billing export")
    print(f"   Dataset        {table.rsplit('.', 1)[0]}")
    print("   Table          Found")
    print(f"   Last modified  {modified:%Y-%m-%d %H:%M %Z}")


def show_costs(month: str | None = None, limit: str | None = None) -> None:
    project, table = billing_settings()
    usage = "Usage: gcp billing [--month YYYY-MM] [--limit N]"
    if month is not None and not re.fullmatch(r"[0-9]{4}-(0[1-9]|1[0-2])", month):
        fail(f"--month takes an invoice month such as 2026-12. {usage}")
    if limit is None:
        limit = "50"
    if not re.fullmatch(r"[1-9][0-9]{0,5}", limit):
        fail(f"--limit takes a whole number from 1 to 999999. {usage}")

    if check_export(table) is None:
        raise SystemExit(1)

    invoice_month = "IF(@month = '', FORMAT_DATE('%Y%m', CURRENT_DATE('America/Los_Angeles')), @month)"
    sql = f"""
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
    try:
        run(
            "bq",
            f"--project_id={project}",
            "--format=pretty",
            "query",
            "--use_legacy_sql=false",
            f"--max_rows={limit}",
            f"--parameter=project::{project}",
            f"--parameter=month::{(month or '').replace('-', '')}",
            f"--parameter=limit:INT64:{limit}",
            sql,
        )
    except subprocess.CalledProcessError:
        print(
            f"Check that Cloud Billing exports Detailed usage cost to {table.rsplit('.', 1)[0]} "
            f"and that you can read {table}.",
            file=sys.stderr,
        )
        raise
