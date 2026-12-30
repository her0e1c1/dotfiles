import os
import subprocess


def required(key: str) -> str:
    value = os.getenv(key)
    if not value:
        raise SystemExit(f"{key} is required")
    return value


def check(
    result: subprocess.CompletedProcess[str] | subprocess.CompletedProcess[bytes],
) -> None:
    if result.returncode < 0:
        raise SystemExit(128 - result.returncode)
    if result.returncode:
        raise SystemExit(result.returncode)
