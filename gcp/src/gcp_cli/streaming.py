import os
import signal
import subprocess
import time
from collections.abc import Generator
from contextlib import contextmanager
from types import FrameType
from typing import Never

from gcp_cli import compose
from gcp_cli.compose import gcloud


@contextmanager
def interrupted() -> Generator[None]:
    def stop(number: int, _frame: FrameType | None) -> Never:
        raise SystemExit(128 + number)

    handlers = {
        sig: signal.signal(sig, stop)
        for sig in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP)
    }
    try:
        yield
    finally:
        for sig, handler in handlers.items():
            signal.signal(sig, handler)


@contextmanager
def cloud_process(
    *args: str, capture: bool, env: dict[str, str] | None = None
) -> Generator[subprocess.Popen[str]]:
    with compose.popen(
        *args,
        stdout=subprocess.PIPE if capture else None,
        stdin=subprocess.DEVNULL,
        env=env,
        start_new_session=True,
    ) as process:
        try:
            yield process
            process.wait()
        finally:
            if process.poll() is None:
                os.killpg(process.pid, signal.SIGTERM)
                try:
                    process.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    os.killpg(process.pid, signal.SIGKILL)
        if process.returncode:
            raise subprocess.CalledProcessError(process.returncode, process.args)


def stream_gcloud(
    *args: str,
    deadline: float | None = None,
    capture: bool = False,
    env: dict[str, str] | None = None,
) -> str:
    with cloud_process(*gcloud.command(*args), capture=capture, env=env) as process:
        timeout = deadline - time.monotonic() if deadline is not None else None
        stdout, _ = process.communicate(timeout=timeout)
        return (stdout or "").rstrip("\n")
