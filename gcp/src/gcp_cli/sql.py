import subprocess
import sys

from gcp_cli.compose import output, run, settings
from gcp_cli.runner import fail


def backup(description: str | None = None, location: str | None = None) -> None:
    values = settings("CLOUDSDK_CORE_PROJECT", "INSTANCE_NAME")
    for key, value in values.items():
        if not value:
            fail(f"{key} is required")
    project = values["CLOUDSDK_CORE_PROJECT"]
    instance = values["INSTANCE_NAME"]
    options = []
    if description:
        options.append(f"--description={description}")
    if location:
        options.append(f"--location={location}")

    print(f"Backing up Cloud SQL instance {project}/{instance}", file=sys.stderr)
    operation = output(
        "gcloud",
        "sql",
        "backups",
        "create",
        f"--project={project}",
        f"--instance={instance}",
        "--async",
        "--format=value(name)",
        *options,
    )
    if not operation:
        fail(
            f"No operation ID returned. Check backups for {project}/{instance} before retrying.",
            1,
        )
    try:
        run(
            "gcloud",
            "sql",
            "operations",
            "wait",
            operation,
            f"--project={project}",
            "--timeout=3600",
        )
    except subprocess.CalledProcessError:
        try:
            status = output(
                "gcloud",
                "sql",
                "operations",
                "describe",
                operation,
                f"--project={project}",
                "--format=value(status)",
            )
        except subprocess.CalledProcessError:
            status = "unknown"
        fail(
            f"Backup operation {operation} did not finish successfully. Last status: {status}",
            1,
        )
