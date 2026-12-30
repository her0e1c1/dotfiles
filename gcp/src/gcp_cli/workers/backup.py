import os
import subprocess
import sys


def backup(args):
    project = os.getenv("CLOUDSDK_CORE_PROJECT")
    instance = os.getenv("INSTANCE_NAME")
    if not project or not instance:
        sys.exit("CLOUDSDK_CORE_PROJECT and INSTANCE_NAME are required")
    print(f"Backing up Cloud SQL instance {project}/{instance}", file=sys.stderr)
    scope = f"--project={project}"
    request = subprocess.run(
        [
            "gcloud",
            "sql",
            "backups",
            "create",
            scope,
            f"--instance={instance}",
            "--async",
            "--format=value(name)",
            *args,
        ],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    if request.returncode:
        sys.exit(request.returncode)
    operation = request.stdout.strip()
    if not operation:
        sys.exit(
            f"No operation ID returned. Check backups for {project}/{instance} before retrying."
        )
    commands = ["gcloud", "sql", "operations"]
    if subprocess.call([*commands, "wait", operation, scope, "--timeout=3600"]):
        status = subprocess.run(
            [*commands, "describe", operation, scope, "--format=value(status)"],
            check=False,
            stdout=subprocess.PIPE,
            text=True,
        )
        last = status.stdout.strip() if status.returncode == 0 else "unknown"
        sys.exit(f"Backup operation {operation} did not finish successfully. Last status: {last}")


if __name__ == "__main__":
    backup(sys.argv[1:])
