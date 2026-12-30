import subprocess
from pathlib import Path
from typing import Never

import typer

ROOT = Path(__file__).resolve().parents[2]
PYTHON = "/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3"


def fail(message: str, code: int = 2) -> Never:
    typer.echo(message, err=True)
    raise typer.Exit(code)


def invoke(*args, capture=False, check=True, **kwargs):
    if capture:
        kwargs["stdout"] = subprocess.PIPE
    try:
        result = subprocess.run(args, check=False, text=True, **kwargs)
    except KeyboardInterrupt:
        raise typer.Exit(130) from None
    except FileNotFoundError:
        fail(f"Command not found: {args[0]}", 127)
    if check and (code := result.returncode):
        raise typer.Exit(128 - code if code < 0 else code)
    return result


def run(*args, **kwargs):
    kwargs.setdefault("cwd", ROOT)
    return invoke(ROOT / "run.sh", *args, **kwargs)


def worker_command(name, *args):
    module = "delete" if name == "delete" else f"workers.{name}"
    return PYTHON, "-B", "-m", f"src.gcp_cli.{module}", *args


def worker(name, *args, **kwargs):
    return run(*worker_command(name, *args), **kwargs)
