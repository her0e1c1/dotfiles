#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import os
import subprocess
import sys
from pathlib import Path


def main(target: str) -> None:
    account = subprocess.run(
        ["gcloud", "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    print("account=" + account.stdout.rstrip("\n"))
    credentials = Path(os.getenv("GOOGLE_APPLICATION_CREDENTIALS", ""))
    print(
        "adc=yes" if credentials.is_file() and credentials.stat().st_size else "adc=no"
    )
    if target:
        context = subprocess.run(
            ["kubectl", "config", "current-context"],
            check=False,
            env={
                **os.environ,
                "KUBECONFIG": str(Path.home() / ".kube" / "targets" / target),
            },
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
        )
        print("context=" + context.stdout.rstrip("\n"))


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "")
