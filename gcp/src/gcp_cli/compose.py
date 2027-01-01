import json
import subprocess
from collections.abc import Sequence
from typing import Any, NamedTuple, Never

from gcp_cli.runner import ROOT, execute, fail


def compose_services(config: bytes) -> dict[str, Any]:
    return json.loads(config.replace(b"$$", b"$"))["services"]


def cloud(*args: str, publish: str | None = None) -> list[str]:
    ports = ["-p", f"127.0.0.1:{publish}:{publish}"] if publish else []
    return [str(ROOT / "bin/gcloud.sh"), *ports, *args]


def exec_cloud(*args: str, publish: str | None = None) -> Never:
    execute(*cloud(*args, publish=publish))


def invoke(
    *args: str, check: bool = True, **options: Any
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cloud(*args), check=check, text=True, **options)


def popen(*args: str, **options: Any) -> subprocess.Popen[str]:
    return subprocess.Popen(cloud(*args), text=True, **options)


def output(*args: str) -> str:
    result = invoke(*args, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE)
    return result.stdout.rstrip("\n")


class Tool(NamedTuple):
    name: str

    def command(self, *args: str, env: Sequence[str] = ()) -> tuple[str, ...]:
        prefix = ("env", *env) if env else ()
        return (*prefix, self.name, *args)

    def run(self, *args: str, env: Sequence[str] = ()) -> None:
        invoke(*self.command(*args, env=env))

    def output(self, *args: str, env: Sequence[str] = ()) -> str:
        return output(*self.command(*args, env=env))

    def json(self, *args: str) -> Any:
        return json.loads(self.output(*args))

    def exec(self, *args: str) -> Never:
        exec_cloud(*self.command(*args))


gcloud = Tool("gcloud")
bq = Tool("bq")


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
