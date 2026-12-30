import os
import re
import subprocess
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Annotated

import typer

from gcp_cli.options import single_value
from gcp_cli.runner import execute, fail
from gcp_cli.target import read_target, target_file, target_names

app = typer.Typer(help="Set up resource inventory or billing exports.")


def target_environment() -> dict[str, str]:
    env = os.environ.copy()
    env.pop("CLOUDSDK_CORE_PROJECT", None)
    return env


@app.command(
    help="Enable the Cloud Asset API on the selected project for gcp resources."
)
def resources() -> None:
    target_file(os.getenv("GCP_TARGET", ""))
    execute(
        "./run.sh",
        "bash",
        "-c",
        'gcloud services enable cloudasset.googleapis.com --project="${CLOUDSDK_CORE_PROJECT:?}"',
        env=target_environment(),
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
    help="Create the BigQuery dataset if missing and save BILLING_TABLE on the selected target. "
    "Set LOCATION with gcp target edit.",
)
def billing(
    datasets: Annotated[
        list[str] | None,
        typer.Option(
            "--dataset",
            callback=single_value,
            metavar="DATASET",
            help="Use DATASET or PROJECT.DATASET. Defaults to billing.",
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
    dataset = datasets[0] if datasets else "billing"
    location = ""
    if export_targets:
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

    result = subprocess.run(
        ["./run.sh", "bash", "container/billing.sh", "export", dataset, location],
        env=target_environment(),
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        text=True,
        check=True,
    )
    table = result.stdout.rstrip("\n")
    if not re.fullmatch(
        r"[a-z0-9-]+\.[A-Za-z0-9_]+\.gcp_billing_export_resource_v1_[A-Za-z0-9_]+",
        table,
    ):
        fail(f"Unexpected billing table: {table}", 1)
    save_table(path, table)
    print(f"Saved BILLING_TABLE={table} in {path}.")
    print("Once the export table appears, run gcp billing.")
