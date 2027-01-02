import json
import os
import re
import subprocess
import sys
from datetime import datetime
from typing import Annotated

import typer

from gcp_cli import compose
from gcp_cli.compose import bq, settings
from gcp_cli.options import non_option
from gcp_cli.runner import fail
from gcp_cli.target import target_file

EXPORT_TABLE = re.compile(
    r"[A-Za-z0-9.:-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+"
)


def check_export(table: str) -> str | None:
    project, dataset, name = table.rsplit(".", 2)
    result = compose.invoke(
        *bq.command("--format=json", "show", f"{project}:{dataset}.{name}"),
        stdin=subprocess.DEVNULL,
        check=False,
        capture_output=True,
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
        bq.run(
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


def billing(
    month: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            metavar="YYYY-MM",
            help="Invoice month. Defaults to the current month in Pacific time.",
        ),
    ] = None,
    limit: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            metavar="N",
            help="Number of resources to show. Defaults to 50.",
        ),
    ] = None,
) -> None:
    """Show resources by net cost from the detailed BigQuery export.

    Run gcp setup billing first. If the export table is missing, show how to enable it.
    """
    show_costs(month, limit)
