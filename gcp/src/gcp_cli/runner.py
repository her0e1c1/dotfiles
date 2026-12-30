import json
import os
import subprocess
import sys
from collections.abc import Generator
from contextlib import contextmanager
from pathlib import Path
from typing import Any, Never

ROOT = Path(__file__).resolve().parents[2]


def fail(message: str, code: int = 2) -> Never:
    print(message, file=sys.stderr)
    raise SystemExit(code)


@contextmanager
def handle_errors() -> Generator[None]:
    try:
        yield
    except subprocess.CalledProcessError as error:
        code = error.returncode
        raise SystemExit(code if code > 0 else 128 - code) from None
    except KeyboardInterrupt:
        raise SystemExit(130) from None
    except json.JSONDecodeError as error:
        fail(f"Invalid JSON from command: {error}", 1)
    except OSError as error:
        fail(str(error), 1)


def execute(*args: str, env: dict[str, str] | None = None) -> Never:
    os.execvpe(args[0], args, os.environ if env is None else env)


def command(*args: str) -> list[str]:
    return ["./run.sh", *args]


def run(*args: str, env: dict[str, str] | None = None) -> None:
    subprocess.run(command(*args), env=env, check=True)


def output(*args: str, env: dict[str, str] | None = None) -> str:
    return subprocess.check_output(
        command(*args), env=env, stdin=subprocess.DEVNULL, text=True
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
