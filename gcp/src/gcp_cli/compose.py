import json
import os
import subprocess
import sys
from pathlib import Path
from typing import Any, Never

from gcp_cli.runner import ROOT, execute, fail
from gcp_cli.target import read_target, target_file

TARGET_KEYS = (
    "GOOGLE_CLOUD_PROJECT",
    "DELETE_ENABLED",
    "LOCATION",
    "CLUSTER_NAME",
    "INSTANCE_NAME",
    "BILLING_TABLE",
)


def target_env_file(
    args: tuple[str, ...], env: dict[str, str], use_target: bool
) -> str:
    for key in TARGET_KEYS:
        env.pop(key, None)
    if not use_target or args[:3] == ("gcloud", "projects", "list"):
        env.pop("GCP_TARGET", None)
        return os.devnull
    if args[:2] == ("gcloud", "auth"):
        return os.devnull
    if target := env.get("GCP_TARGET"):
        path = target_file(target)
        if not path.is_file():
            fail(f"Missing {path}. Create it with: gcp target add {target}")
        project = env.get("CLOUDSDK_CORE_PROJECT") or read_target(path).project
        if not project:
            fail("GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit")
        env["CLOUDSDK_CORE_PROJECT"] = project
        return str(path)
    if args[0] in {"kubectl", "k9s"}:
        print(
            "No target is selected, so no cluster is. Choose a target with gcp use, or pass --kubeconfig.",
            file=sys.stderr,
        )
    elif not env.get("CLOUDSDK_CORE_PROJECT") and not env.get(
        "CLOUDSDK_ACTIVE_CONFIG_NAME"
    ):
        print(
            "No target is selected. Choose one with gcp use, or pass --project.",
            file=sys.stderr,
        )
        env["CLOUDSDK_CORE_PROJECT"] = ""
    return os.devnull


def cloud(
    *args: str,
    env: dict[str, str] | None = None,
    publish: str | None = None,
    capture: bool = False,
    use_target: bool = True,
) -> tuple[list[str], dict[str, str]]:
    environment = (os.environ if env is None else env).copy()
    if kubeconfig := environment.get("KUBECONFIG"):
        fail(
            f"KUBECONFIG={kubeconfig} is set, but the container cannot read it.\n"
            "Unset KUBECONFIG, or pass a file in this directory with --kubeconfig."
        )
    environment.pop("COMPOSE_PROJECT_NAME", None)
    environment.pop("COMPOSE_REMOVE_ORPHANS", None)
    command = [
        "docker",
        "compose",
        "-p",
        "gcp",
        "--env-file",
        target_env_file(args, environment, use_target),
        "-f",
        str(ROOT / "compose.yaml"),
        "run",
        "--rm",
    ]
    if args[:3] != ("gcloud", "auth", "login") and args[:4] != (
        "gcloud",
        "auth",
        "application-default",
        "login",
    ):
        command.append("-q")
    if capture or not all(os.isatty(fd) for fd in range(3)):
        command.append("-T")
    if publish:
        command.extend(["-p", f"127.0.0.1:{publish}:{publish}"])
    cwd = Path.cwd()
    pwd = Path(environment.get("PWD", ""))
    if pwd.is_absolute() and pwd.is_dir() and pwd.samefile(cwd):
        cwd = pwd
    command.extend(["-v", f"{cwd}:{cwd}", "-w", str(cwd), "gcloud", *args])
    return command, environment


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
