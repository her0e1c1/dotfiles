import os
import subprocess
import sys
from pathlib import Path
from tempfile import NamedTemporaryFile

from gcp_cli.runner import fail, output, run, settings


def backup(*args: str) -> None:
    values = settings("CLOUDSDK_CORE_PROJECT", "INSTANCE_NAME")
    for key, value in values.items():
        if not value:
            fail(f"{key} is required")
    project = values["CLOUDSDK_CORE_PROJECT"]
    instance = values["INSTANCE_NAME"]
    if any(
        not arg.startswith(("--description=", "--location="))
        or not arg.partition("=")[2]
        for arg in args
    ):
        fail("Usage: gcp sql backup [--description TEXT] [--location LOCATION]")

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
        *args,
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


def save_report(command: list[str], env: dict[str, str], path: Path) -> None:
    with NamedTemporaryFile(dir=path.parent, delete=False) as temp:
        report = Path(temp.name)
        try:
            with subprocess.Popen(command, env=env, stdout=subprocess.PIPE) as process:
                assert process.stdout is not None
                while chunk := os.read(process.stdout.fileno(), 65536):
                    temp.write(chunk)
                    sys.stdout.buffer.write(chunk)
                    sys.stdout.buffer.flush()
                if status := process.wait():
                    raise subprocess.CalledProcessError(status, command)
            temp.close()
            report.replace(path)
        finally:
            report.unlink(missing_ok=True)
