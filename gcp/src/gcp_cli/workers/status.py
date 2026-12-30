import json
import os
import subprocess
import sys
from pathlib import Path


def probe(target):
    account = subprocess.check_output(
        ["gcloud", "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"], text=True
    ).strip()
    credentials = Path(os.environ["GOOGLE_APPLICATION_CREDENTIALS"])
    result = {"account": account, "adc": credentials.is_file() and credentials.stat().st_size > 0}
    if target:
        kubeconfig = Path.home() / ".kube/targets" / target
        context = subprocess.run(
            ["kubectl", "config", "current-context"],
            check=False,
            env={**os.environ, "KUBECONFIG": str(kubeconfig)},
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
        )
        result["context"] = context.stdout.strip() if context.returncode == 0 else ""
    return result


if __name__ == "__main__":
    print(json.dumps(probe(sys.argv[1])))
