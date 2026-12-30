import os
import sys
from pathlib import Path
from typing import Never

ROOT = Path(__file__).resolve().parents[2]


def fail(message: str, code: int = 2) -> Never:
    print(message, file=sys.stderr)
    raise SystemExit(code)


def execute(*args: str, env: dict[str, str] | None = None) -> Never:
    os.execvpe(args[0], args, os.environ if env is None else env)
