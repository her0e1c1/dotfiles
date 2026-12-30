import json
import os
import subprocess
from typing import Any, Never

from gcp_cli.runner import ROOT, execute, fail


def cloud(
    *args: str,
    env: dict[str, str] | None = None,
    publish: str | None = None,
    capture: bool = False,
    use_target: bool = True,
) -> tuple[list[str], dict[str, str]]:
    command = [str(ROOT / "bin/gcloud.sh")]
    if not use_target:
        command.append("-n")
    if capture:
        command.append("-T")
    if publish:
        command.extend(["-p", f"127.0.0.1:{publish}:{publish}"])
    return [*command, *args], (os.environ if env is None else env).copy()


def exec_cloud(
    *args: str, env: dict[str, str] | None = None, publish: str | None = None
) -> Never:
    command, environment = cloud(*args, env=env, publish=publish)
    execute(*command, env=environment)


def run(*args: str, env: dict[str, str] | None = None) -> None:
    command, environment = cloud(*args, env=env)
    subprocess.run(command, env=environment, check=True)


def output(*args: str, env: dict[str, str] | None = None) -> str:
    command, environment = cloud(*args, env=env, capture=True)
    return subprocess.check_output(
        command, env=environment, stdin=subprocess.DEVNULL, text=True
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
