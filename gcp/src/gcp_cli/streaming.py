import os
import secrets
import shlex
import signal
import subprocess
import sys
import time
from collections.abc import Generator
from contextlib import contextmanager
from dataclasses import dataclass
from types import FrameType
from typing import Never

from gcp_cli import compose
from gcp_cli.compose import active_project, gcloud, settings
from gcp_cli.runner import fail
from gcp_cli.target import region_for_location

BUILD_TIMEOUT = 3600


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


@dataclass(frozen=True)
class Scope:
    project: str
    region: str

    @property
    def flags(self) -> list[str]:
        return [f"--project={self.project}", f"--region={self.region}", "--quiet"]


def wait_for_build(build_id: str, scope: Scope) -> None:
    deadline = time.monotonic() + BUILD_TIMEOUT
    try:
        stream_gcloud(
            "beta",
            "builds",
            "log",
            build_id,
            *scope.flags,
            "--stream",
            deadline=deadline,
        )
    except subprocess.CalledProcessError:
        print(
            f"Warning: could not stream the logs of build {build_id}. Waiting for its final status.",
            file=sys.stderr,
        )
    while time.monotonic() < deadline:
        try:
            status = stream_gcloud(
                "builds",
                "describe",
                build_id,
                *scope.flags,
                "--format=value(status)",
                deadline=deadline,
                capture=True,
            )
        except subprocess.CalledProcessError:
            fail(f"Could not get the status of build: {build_id}", 1)
        if status == "SUCCESS":
            print(f"Build succeeded: {build_id}")
            return
        if status not in {"STATUS_UNKNOWN", "PENDING", "QUEUED", "WORKING"}:
            fail(f"Build finished with status={status}: {build_id}", 1)
        time.sleep(max(0, min(10, deadline - time.monotonic())))
    raise subprocess.TimeoutExpired("gcloud builds describe", BUILD_TIMEOUT)


def build(
    project: str, region: str, name: str, *options: str, dry_run: bool = False
) -> None:
    scope = Scope(project, region)
    args = ["builds", "triggers", "run", name, *scope.flags, *options]
    if dry_run:
        print(shlex.join(gcloud.command(*args)))
        return
    values = settings("CLOUDSDK_CORE_PROJECT", "LOCATION")
    if project != values["CLOUDSDK_CORE_PROJECT"] or region != region_for_location(
        values["LOCATION"]
    ):
        fail("The target project or region changed. Choose the trigger again.", 1)
    build_id = gcloud.output(*args, "--format=value(metadata.build.id)")
    if not build_id:
        fail("Cloud Build returned no build ID.", 1)
    print(f"Started build: {build_id}", flush=True)
    with interrupted():
        try:
            wait_for_build(build_id, scope)
        except subprocess.TimeoutExpired:
            fail(f"Timed out after 60 minutes waiting for build: {build_id}", 124)


def listen(topic: str) -> None:
    name = topic.rsplit("/", 1)[-1][:200]
    subscription = f"listen-{name}-{secrets.token_hex(16)}"
    project = active_project()
    env = os.environ.copy()
    env.pop("GCP_TARGET", None)
    base = [f"--project={project}", "pubsub", "subscriptions"]
    with interrupted():
        stream_gcloud(
            *base,
            "create",
            subscription,
            "--topic",
            topic,
            "--expiration-period=1d",
            "--message-retention-duration=10m",
            env=env,
        )
        try:
            while True:
                stream_gcloud(
                    *base,
                    "pull",
                    subscription,
                    "--auto-ack",
                    "--limit=100",
                    "--format=value(message.data.decode(base64).decode(utf-8))",
                    env=env,
                )
                time.sleep(1)
        finally:
            try:
                command = gcloud.command(
                    *base,
                    "delete",
                    subscription,
                    "--quiet",
                )
                compose.invoke(
                    *command,
                    env=env,
                    stdin=subprocess.DEVNULL,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            except (OSError, subprocess.CalledProcessError):
                print(
                    f"Warning: could not delete subscription {subscription}",
                    file=sys.stderr,
                )
