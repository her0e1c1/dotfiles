import json
import os
import subprocess
import sys
from collections.abc import Generator
from contextlib import contextmanager
from pathlib import Path
from typing import Never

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
