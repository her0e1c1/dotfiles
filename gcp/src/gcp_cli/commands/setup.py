import os
import re
import subprocess
import sys
from typing import Annotated

import typer

from gcp_cli import compose
from gcp_cli.commands.billing import EXPORT_TABLE, check_export
from gcp_cli.compose import active_project, bq, gcloud, settings
from gcp_cli.options import single_value
from gcp_cli.runner import fail
from gcp_cli.target import (
    read_target,
    region_for_location,
    save_setting,
    target_file,
    target_names,
)

app = typer.Typer(help="Set up resource inventory or billing exports.")


@app.command(
    help="Enable the Cloud Asset API on the selected project for gcp resources."
)
def resources() -> None:
    target_file(os.getenv("GCP_TARGET", ""))
    project = active_project()
    gcloud.run(
        "services",
        "enable",
        "cloudasset.googleapis.com",
        f"--project={project}",
    )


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
    account = gcloud.output(
        "billing",
        "projects",
        "describe",
        project,
        "--format=value(billingAccountName)",
    ).removeprefix("billingAccounts/")
    if not re.fullmatch(r"[A-Za-z0-9]{6}(?:-[A-Za-z0-9]{6}){2}", account):
        fail(f"No billing account found for {project}.", 1)
    command = bq.command(
        f"--location={region_for_location(location)}",
        "mk",
        "--dataset",
        "--force",
        f"{destination}:{name}",
    )
    try:
        compose.invoke(*command, stdin=subprocess.DEVNULL, stdout=sys.stderr)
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


@app.command(
    help="Check the saved export. For a new destination, create the dataset and save BILLING_TABLE. "
    "Enable Detailed usage cost in the Cloud Billing console.",
)
def billing(
    datasets: Annotated[
        list[str] | None,
        typer.Option(
            "--dataset",
            callback=single_value,
            metavar="DATASET",
            help="Use DATASET or PROJECT.DATASET. Defaults to the saved destination or billing.",
        ),
    ] = None,
    export_targets: Annotated[
        list[str] | None,
        typer.Option(
            "--export-target",
            callback=single_value,
            metavar="TARGET",
            autocompletion=target_names,
            help="Use this target's project and location with DATASET alone. "
            "Both projects must share a billing account.",
        ),
    ] = None,
) -> None:
    path = target_file(os.getenv("GCP_TARGET", ""))
    dataset = datasets[0] if datasets else None
    location = ""
    if export_targets:
        if dataset is None:
            dataset = "billing"
        export_target = export_targets[0]
        if "." in dataset:
            fail("With --export-target, use --dataset DATASET without a project ID.")
        destination = target_file(export_target)
        if not destination.is_file():
            fail(
                f"Missing {destination}. Create it with gcp target add {export_target}."
            )
        values = read_target(destination)
        project = values.project
        location = values.region
        if not project or not location:
            fail(
                f"Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit {export_target}."
            )
        dataset = f"{project}.{dataset}"

    table, save = setup_export(dataset, location)
    if save:
        save_setting(path, "BILLING_TABLE", table)
        print(f"Saved BILLING_TABLE={table} in {path}.")
    if check_export(table) is not None:
        print(f"Export table found: {table}. Run gcp billing to check costs.")
