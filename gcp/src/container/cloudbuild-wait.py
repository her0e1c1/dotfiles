#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import signal
import subprocess
import sys
import time


def wait(build_id: str, region: str) -> None:
    scope = [build_id, "--region", region]
    logs = subprocess.run(
        ["gcloud", "beta", "builds", "log", *scope, "--stream"], check=False
    )
    if logs.returncode:
        print(
            f"Warning: could not stream the logs of build {build_id}. Waiting for its final status.",
            file=sys.stderr,
        )

    while True:
        result = subprocess.run(
            ["gcloud", "builds", "describe", *scope, "--format=value(status)"],
            check=False,
            stdout=subprocess.PIPE,
            text=True,
        )
        if result.returncode:
            raise SystemExit(f"Could not get the status of build: {build_id}")
        status = result.stdout.rstrip("\n")
        if status == "SUCCESS":
            print(f"Build succeeded: {build_id}")
            return
        if status not in {"STATUS_UNKNOWN", "PENDING", "QUEUED", "WORKING"}:
            raise SystemExit(f"Build finished with status={status}: {build_id}")
        time.sleep(10)


if __name__ == "__main__":
    signal.signal(signal.SIGINT, signal.SIG_DFL)
    wait(*sys.argv[1:])
