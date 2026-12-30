import os
import re
import sys
import tempfile
from pathlib import Path
from typing import Annotated, Literal

import typer

from .config import Target
from .runner import fail, run


def setup(
    service: Literal["resources", "billing"],
    dataset: Annotated[
        str | None,
        typer.Option(help="Billing only. DATASET or PROJECT.DATASET. Defaults to billing."),
    ] = None,
):
    """Enable Cloud Asset or create the billing export dataset and save BILLING_TABLE."""
    target = Target.load()
    env = os.environ.copy()
    env.pop("CLOUDSDK_CORE_PROJECT", None)
    if service == "resources":
        if dataset is not None:
            fail("Only gcp setup billing accepts --dataset.")
        run(
            "gcloud",
            "services",
            "enable",
            "cloudasset.googleapis.com",
            f"--project={target.project}",
            env=env,
        )
        return
    if not target.region:
        fail(
            f"DEFAULT_LOCATION is required for billing setup. Run gcp target edit to set it in ~/.config/gcp/{target.path.name}."
        )
    if dataset is None:
        dataset = "billing"
    if not re.fullmatch(r"([a-z][a-z0-9-]*\.)?[A-Za-z0-9_]+", dataset):
        fail("Use --dataset DATASET or --dataset PROJECT.DATASET.")
    project, _, name = dataset.rpartition(".")
    project = project or target.project
    if not re.fullmatch("[a-z0-9-]+", project):
        fail("Invalid project ID.")
    result = run(
        "gcloud",
        "billing",
        "projects",
        "describe",
        target.project,
        "--format=value(billingAccountName)",
        env=env,
        capture=True,
    )
    account = result.stdout.strip().removeprefix("billingAccounts/")
    if not re.fullmatch("[A-Za-z0-9]{6}-[A-Za-z0-9]{6}-[A-Za-z0-9]{6}", account):
        fail(f"No billing account found for {target.project}.", 1)
    typer.echo(f"https://console.cloud.google.com/billing/{account}/export", err=True)
    run(
        "bq",
        f"--location={target.region}",
        "mk",
        "--dataset",
        "--force",
        f"{project}:{name}",
        env=env,
        stdout=sys.stderr,
    )
    typer.echo(
        f"Enable Detailed usage cost for {project}.{name} in the Cloud Billing console.", err=True
    )
    table = f"{project}.{name}.gcp_billing_export_resource_v1_{account.replace('-', '_')}"
    save_table(target.path, table)
    typer.echo(f"Saved BILLING_TABLE={table} in {target.path}.")
    typer.echo("Once the export table appears, run gcp billing.")


def save_table(path: Path, table: str):
    lines = [
        line
        for line in path.read_text().splitlines()
        if not re.match(r"\s*(export\s+)?BILLING_TABLE\s*=", line)
    ]
    with tempfile.NamedTemporaryFile(mode="w", dir=path.parent, delete_on_close=False) as f:
        f.write("\n".join([*lines, f"BILLING_TABLE={table}", ""]))
        f.close()
        os.replace(f.name, path)


def billing(
    month: Annotated[
        str | None,
        typer.Option(help="Invoice month YYYY-MM, defaulting to the current Pacific month."),
    ] = None,
    limit: Annotated[
        int, typer.Option(min=1, max=999999, help="Number of resources to show.")
    ] = 50,
):
    """List resources by net cost from the BigQuery detailed billing export."""
    if month is not None and not re.fullmatch("[0-9]{4}-(0[1-9]|1[0-2])", month):
        fail("--month takes an invoice month such as 2026-12.")
    target = Target.load()
    table = target.billing_table
    if not table:
        fail("BILLING_TABLE is required. Run gcp setup billing.")
    if not re.fullmatch(
        r"[A-Za-z0-9.:-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+", table
    ):
        fail("BILLING_TABLE must be a detailed usage cost table.")
    project = os.getenv("CLOUDSDK_CORE_PROJECT") or target.project
    invoice_month = (
        "IF(@month = '', FORMAT_DATE('%Y%m', CURRENT_DATE('America/Los_Angeles')), @month)"
    )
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
    result = run(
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
        check=False,
    )
    if result.returncode:
        fail(
            f"Check that Cloud Billing exports Detailed usage cost to {table.rsplit('.', 1)[0]} and that you can read {table}.",
            result.returncode,
        )
