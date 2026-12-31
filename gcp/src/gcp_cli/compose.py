import json
import subprocess
from typing import Any, Never

from gcp_cli.runner import ROOT, execute, fail


def compose_services(config: bytes) -> dict[str, Any]:
    return json.loads(config.replace(b"$$", b"$"))["services"]


def cloud(*args: str, publish: str | None = None) -> list[str]:
    ports = ["-p", f"127.0.0.1:{publish}:{publish}"] if publish else []
    return [str(ROOT / "bin/gcloud.sh"), *ports, *args]


def exec_cloud(*args: str, publish: str | None = None) -> Never:
    execute(*cloud(*args, publish=publish))


def run(*args: str) -> None:
    subprocess.run(cloud(*args), check=True)


def output(*args: str) -> str:
    return subprocess.check_output(
        cloud(*args), stdin=subprocess.DEVNULL, text=True
    ).rstrip("\n")


def json_output(*args: str) -> Any:
    return json.loads(output(*args))


def settings(*keys: str) -> dict[str, str]:
    values = dict.fromkeys(keys, "")
    for item in output("printenv", "-0").split("\0"):
        key, _, value = item.partition("=")
        if key in values:
            values[key] = value
    return values


def active_project() -> str:
    project = settings("CLOUDSDK_CORE_PROJECT")["CLOUDSDK_CORE_PROJECT"]
    if not project:
        fail("Choose a target with gcp use.")
    return project
