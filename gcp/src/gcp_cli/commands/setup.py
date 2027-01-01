import os
import re
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Annotated

import typer

from gcp_cli.billing import check_export, setup_export
from gcp_cli.compose import active_project, run
from gcp_cli.options import single_value
from gcp_cli.runner import fail
from gcp_cli.target import read_target, target_file, target_names

app = typer.Typer(help="Set up resource inventory or billing exports.")


@app.command(
    help="Enable the Cloud Asset API on the selected project for gcp resources."
)
def resources() -> None:
    target_file(os.getenv("GCP_TARGET", ""))
    project = active_project()
    run(
        "gcloud",
        "services",
        "enable",
        "cloudasset.googleapis.com",
        f"--project={project}",
    )


def save_table(path: Path, table: str) -> None:
    settings = re.sub(
        rb"(?m)^[ \t]*(?:export[ \t]+)?BILLING_TABLE[ \t]*=.*(?:\n|$)",
        b"",
        path.read_bytes(),
    )
    if settings and not settings.endswith(b"\n"):
        settings += b"\n"
    with NamedTemporaryFile(dir=path.parent, delete=False) as temp:
        replacement = Path(temp.name)
        try:
            temp.write(settings)
            temp.write(f"BILLING_TABLE={table}\n".encode())
            temp.flush()
            replacement.replace(path)
        finally:
            replacement.unlink(missing_ok=True)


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
        save_table(path, table)
        print(f"Saved BILLING_TABLE={table} in {path}.")
    if check_export(table) is not None:
        print(f"Export table found: {table}. Run gcp billing to check costs.")
