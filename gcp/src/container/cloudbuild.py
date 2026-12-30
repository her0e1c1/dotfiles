#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import signal
import subprocess
import sys
from pathlib import Path

from common import check, required
from region import region_for_location


def run(args: list[str]) -> None:
    region = region_for_location(required("LOCATION"))
    project = required("CLOUDSDK_CORE_PROJECT")
    if args[1:3] != [f"--project={project}", f"--region={region}"]:
        raise SystemExit(
            "The target project or region changed. Choose the trigger again."
        )

    result = subprocess.run(
        [
            "gcloud",
            "builds",
            "triggers",
            "run",
            *args,
            "--format=value(metadata.build.id)",
        ],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    check(result)
    build_id = result.stdout.rstrip("\n")
    if not build_id:
        raise SystemExit("Cloud Build returned no build ID.")
    print(f"Started build: {build_id}", flush=True)

    wait = Path(__file__).with_name("cloudbuild-wait.py")
    result = subprocess.run(
        [
            "timeout",
            "--foreground",
            "--kill-after=5s",
            "60m",
            sys.executable,
            str(wait),
            build_id,
            region,
        ],
        check=False,
    )
    if result.returncode in (124, 137, -signal.SIGKILL):
        print(
            f"Timed out after 60 minutes waiting for build: {build_id}", file=sys.stderr
        )
    check(result)


if __name__ == "__main__":
    signal.signal(signal.SIGINT, signal.SIG_DFL)
    run(sys.argv[1:])
