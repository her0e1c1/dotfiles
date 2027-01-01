import os
import signal
import socket
import subprocess
import time
from contextlib import chdir, contextmanager
from pathlib import Path

from gcp_cli.compose import cloud
from tests.support import run

from .base import SmokeCase


def containers():
    return run(
        "docker", "ps", "-q", "--filter", f"volume={Path.cwd()}"
    ).stdout.splitlines()


def wait_for(condition, seconds):
    deadline = time.monotonic() + seconds
    while not condition():
        assert time.monotonic() < deadline, "timed out waiting for container"
        time.sleep(0.25)


@contextmanager
def launch(*args, publish=None):
    command = cloud(*args, publish=publish)
    with subprocess.Popen(
        command, stdin=subprocess.DEVNULL, start_new_session=True
    ) as process:
        try:
            wait_for(containers, 30)
            yield process
            wait_for(lambda: not containers(), 10)
            process.wait(timeout=10)
        finally:
            if process.poll() is None:
                os.killpg(process.pid, signal.SIGKILL)


class Lifecycle(SmokeCase):
    def setUp(self):
        super().setUp()
        Path("work").mkdir()
        self.enterContext(chdir("work"))
        self.addCleanup(self.remove_containers)

    def remove_containers(self):
        if remaining := containers():
            run("docker", "rm", "-fv", *remaining)

    def test_signal_stops_container(self):
        for sig in (signal.SIGTERM, signal.SIGHUP):
            with self.subTest(sig=sig), launch("sleep", "60") as process:
                os.killpg(process.pid, sig)

    def test_published_port_stays_open_during_another_command_and_closes_with_its_container(
        self,
    ):
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            port = str(sock.getsockname()[1])
        url = f"http://127.0.0.1:{port}/"
        curl = ["curl", "--max-time", "2", "-fsS", "-o", os.devnull, url]
        with launch(
            "/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3",
            "-m",
            "http.server",
            port,
            "--bind",
            "0.0.0.0",
            publish=port,
        ) as process:
            wait_for(lambda: subprocess.run(curl, check=False).returncode == 0, 30)
            run(self.bin / "gcloud.sh", "true")
            run(*curl)
            (container,) = containers()
            assert (
                run("docker", "port", container).stdout
                == f"{port}/tcp -> 127.0.0.1:{port}"
            )
            os.killpg(process.pid, signal.SIGTERM)
        run(*curl, code=None)
