#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import subprocess
import sys

from common import check, required


def usage() -> None:
    print(
        "Usage: mysql.py backup [--description=TEXT] [--location=LOCATION]",
        file=sys.stderr,
    )
    raise SystemExit(2)


def backup(args: list[str]) -> None:
    project = required("CLOUDSDK_CORE_PROJECT")
    instance = required("INSTANCE_NAME")
    for arg in args:
        name, _, value = arg.partition("=")
        if name not in ("--description", "--location") or not value:
            usage()

    print(f"Backing up Cloud SQL instance {project}/{instance}", file=sys.stderr)
    create = subprocess.run(
        [
            "gcloud",
            "sql",
            "backups",
            "create",
            f"--project={project}",
            f"--instance={instance}",
            "--async",
            "--format=value(name)",
            *args,
        ],
        stdout=subprocess.PIPE,
        text=True,
        check=False,
    )
    check(create)
    operation = create.stdout.rstrip("\n")
    if not operation:
        raise SystemExit(
            f"No operation ID returned. Check backups for {project}/{instance} before retrying."
        )

    command = ["gcloud", "sql", "operations"]
    options = [operation, f"--project={project}"]
    wait = subprocess.run([*command, "wait", *options, "--timeout=3600"], check=False)
    if wait.returncode:
        describe = subprocess.run(
            [*command, "describe", *options, "--format=value(status)"],
            stdout=subprocess.PIPE,
            text=True,
            check=False,
        )
        status = describe.stdout.rstrip("\n") if describe.returncode == 0 else "unknown"
        raise SystemExit(
            f"Backup operation {operation} did not finish successfully. Last status: {status}"
        )


if __name__ == "__main__":
    if sys.argv[1:2] != ["backup"]:
        usage()
    backup(sys.argv[2:])
