import os
import subprocess
import sys
import time

WAIT_SECONDS = 3600


def wait(build_id, region):
    deadline = time.monotonic() + WAIT_SECONDS
    scope = [build_id, "--region", region]
    stream = subprocess.run(
        ["gcloud", "beta", "builds", "log", *scope, "--stream"], check=False, timeout=WAIT_SECONDS
    )
    if stream.returncode:
        print(
            f"Warning: could not stream the logs of build {build_id}. Waiting for its final status.",
            file=sys.stderr,
        )
    while (remaining := deadline - time.monotonic()) > 0:
        result = subprocess.run(
            ["gcloud", "builds", "describe", *scope, "--format=value(status)"],
            check=False,
            stdout=subprocess.PIPE,
            text=True,
            timeout=remaining,
        )
        if result.returncode:
            raise SystemExit(f"Could not get the status of build: {build_id}")
        status = result.stdout.strip()
        if status == "SUCCESS":
            print(f"Build succeeded: {build_id}")
            return
        if status not in {"STATUS_UNKNOWN", "PENDING", "QUEUED", "WORKING"}:
            raise SystemExit(f"Build finished with status={status}: {build_id}")
        time.sleep(max(0, min(10, deadline - time.monotonic())))
    raise TimeoutError


def trigger(mode, name, *flags):
    if not name:
        raise SystemExit("A build trigger is required")
    region = os.getenv("DEFAULT_LOCATION")
    if not region:
        raise SystemExit("DEFAULT_LOCATION is required")
    command = ["gcloud", "builds", "triggers", "run", name]
    if mode == "run":
        project = os.getenv("CLOUDSDK_CORE_PROJECT")
        if not project or flags[:2] != (f"--project={project}", f"--region={region}"):
            raise SystemExit("The target project or region changed. Choose the trigger again.")
        command.extend(flags)
    elif mode == "build-trigger" and len(flags) <= 1:
        command.extend(["--region", region])
        if flags:
            command.append(f"--substitutions={flags[0]}")
    else:
        raise SystemExit(2)
    result = subprocess.run(
        [*command, "--format=value(metadata.build.id)"],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    if result.returncode:
        raise SystemExit(result.returncode)
    build_id = result.stdout.strip()
    if not build_id:
        raise SystemExit("Cloud Build returned no build ID.")
    print(f"Started build: {build_id}", flush=True)
    try:
        wait(build_id, region)
    except (subprocess.TimeoutExpired, TimeoutError):
        print(f"Timed out after 60 minutes waiting for build: {build_id}", file=sys.stderr)
        raise SystemExit(124 if mode == "run" else 1) from None


if __name__ == "__main__":
    try:
        trigger(*sys.argv[1:])
    except KeyboardInterrupt:
        sys.exit(130)
