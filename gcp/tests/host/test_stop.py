import os
import signal
import socket
import subprocess
import time
from contextlib import contextmanager
from pathlib import Path

import pytest

from ..support import PYTHON, ROOT, run


def containers():
    return run(
        "docker", "ps", "-q", "--filter", f"volume={Path.cwd()}"
    ).stdout.splitlines()


def wait_for(condition, seconds):
    deadline = time.monotonic() + seconds
    while not condition():
        assert time.monotonic() < deadline, "timed out waiting for container"
        time.sleep(0.25)


@pytest.fixture(autouse=True)
def workspace(scratch_docker, tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    work = tmp_path / "work"
    work.mkdir()
    monkeypatch.chdir(work)
    yield
    if remaining := containers():
        run("docker", "rm", "-fv", *remaining)


@contextmanager
def launch(*args):
    with subprocess.Popen(
        [ROOT / "run.sh", *args], stdin=subprocess.DEVNULL, start_new_session=True
    ) as process:
        try:
            wait_for(containers, 30)
            yield process
            wait_for(lambda: not containers(), 10)
            process.wait(timeout=10)
        finally:
            if process.poll() is None:
                os.killpg(process.pid, signal.SIGKILL)


@pytest.mark.parametrize(
    "sig", [signal.SIGTERM, signal.SIGHUP], ids=["timeout", "terminal_closed"]
)
def test_signal_stops_container(sig):
    with launch("sleep", "60") as process:
        os.killpg(process.pid, sig)


def test_published_port_stays_open_during_another_command_and_closes_with_its_container():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = str(sock.getsockname()[1])
    url = f"http://127.0.0.1:{port}/"
    curl = ["curl", "--max-time", "2", "-fsS", "-o", os.devnull, url]
    with launch(
        "--publish", port, PYTHON, "-m", "http.server", port, "--bind", "0.0.0.0"
    ) as process:
        wait_for(lambda: subprocess.run(curl, check=False).returncode == 0, 30)
        run(ROOT / "run.sh", "true")
        run(*curl)
        (container,) = containers()
        assert (
            run("docker", "port", container).stdout == f"{port}/tcp -> 127.0.0.1:{port}"
        )
        os.killpg(process.pid, signal.SIGTERM)
    run(*curl, code=None)
