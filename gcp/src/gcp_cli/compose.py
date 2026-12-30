import json
import subprocess
from typing import Any, Never

from gcp_cli.runner import ROOT, execute, fail


def cloud(*args: str, publish: str | None = None) -> list[str]:
    ports = ["-p", f"127.0.0.1:{publish}:{publish}"] if publish else []
    return [str(ROOT / "bin/gcloud.sh"), *ports, *args]


def exec_cloud(*args: str, publish: str | None = None) -> Never:
    execute(*cloud(*args, publish=publish))


def run(*args: str, env: dict[str, str] | None = None) -> None:
    subprocess.run(cloud(*args), env=env, check=True)


def output(*args: str, env: dict[str, str] | None = None) -> str:
    return subprocess.check_output(
        cloud(*args), env=env, stdin=subprocess.DEVNULL, text=True
    ).rstrip("\n")


def json_output(*args: str, env: dict[str, str] | None = None) -> Any:
    return json.loads(output(*args, env=env))


def settings(*keys: str, env: dict[str, str] | None = None) -> dict[str, str]:
    values = dict.fromkeys(keys, "")
    for item in output("printenv", "-0", env=env).split("\0"):
        key, _, value = item.partition("=")
        if key in values:
            values[key] = value
    return values


def active_project(*, env: dict[str, str] | None = None) -> str:
    project = settings("CLOUDSDK_CORE_PROJECT", env=env)["CLOUDSDK_CORE_PROJECT"]
    if not project:
        fail("CLOUDSDK_CORE_PROJECT is required. Choose a target with gcp use.")
    return project
