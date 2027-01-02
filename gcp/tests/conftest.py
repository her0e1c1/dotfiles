import io
import os
import subprocess
import sys
from unittest import mock

import pytest

from gcp_cli import cli, compose, target
from gcp_cli.commands import target as target_command
from gcp_cli.commands.delete import guard
from gcp_cli.runner import handle_errors

from .fake import FakeCloud, FakeProcess
from .support import ROOT


@pytest.fixture(autouse=True)
def isolate(monkeypatch):
    monkeypatch.chdir(ROOT)
    for name in (
        "GCP_TARGET",
        "CLOUDSDK_CORE_PROJECT",
        "CLOUDSDK_ACTIVE_CONFIG_NAME",
        "KUBECONFIG",
    ):
        monkeypatch.delenv(name, raising=False)


@pytest.fixture
def fake_cloud(monkeypatch):
    fake = FakeCloud()

    def unfaked(*args, **options):
        raise AssertionError(f"Container command outside the fake: {args}")

    monkeypatch.setattr(compose, "invoke", fake.invoke)
    killpg = os.killpg

    def kill_group(pid, sig):
        pid.terminate() if isinstance(pid, FakeProcess) else killpg(pid, sig)

    monkeypatch.setattr(os, "killpg", kill_group)
    monkeypatch.setattr(compose, "popen", fake.popen)
    monkeypatch.setattr(compose, "exec_cloud", fake.exec_cloud)
    monkeypatch.setattr(compose, "cloud", unfaked)
    return fake


def load_target(path, env):
    values = dict.fromkeys(
        (
            "GOOGLE_CLOUD_PROJECT",
            "DELETE_ENABLED",
            "LOCATION",
            "CLUSTER_NAME",
            "CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT",
            "INSTANCE_NAME",
            "MYSQL_USER",
            "MYSQL_PWD",
        ),
        "",
    )
    for line in path.read_text().splitlines():
        key, separator, value = line.partition("=")
        if separator and key in values:
            values[key] = value
    for key in ("INSTANCE_NAME", "MYSQL_USER", "MYSQL_PWD"):
        values[key] = "set" if values[key] else ""
    return values


@pytest.fixture
def home(tmp_path, monkeypatch):
    directory = tmp_path / "home"
    (directory / ".config/gcp").mkdir(parents=True)
    monkeypatch.setenv("HOME", str(directory))
    monkeypatch.setattr(target, "load", load_target)
    return directory


@pytest.fixture
def write_target(home):
    def write(name="dev", **values):
        values = {"GOOGLE_CLOUD_PROJECT": "demo-project"} | values
        path = home / ".config/gcp" / f"{name}.env"
        path.write_text("".join(f"{key}={value}\n" for key, value in values.items()))
        return path

    return write


@pytest.fixture
def gcp(monkeypatch, fake_cloud, home, tmp_path):
    empty = tmp_path / "no-programs"
    empty.mkdir()
    monkeypatch.setattr(cli.app, "registered_groups", list(cli.app.registered_groups))

    def run(*args, tty=False):
        with monkeypatch.context() as patch, mock.patch.dict(os.environ):
            os.environ["PATH"] = str(empty)
            patch.setattr(sys, "argv", ["gcp", *args])
            for stream in (sys.stdin, sys.stdout):
                patch.setattr(stream, "isatty", lambda: tty, raising=False)
            with pytest.raises(SystemExit) as error, handle_errors():
                cli.main()
        return error.value.code or 0

    return run


@pytest.fixture
def prompts(monkeypatch):
    class Prompts(list):
        def __init__(self):
            super().__init__()
            self.answers = []

    asked = Prompts()

    def ask(prompt):
        asked.append(prompt)
        return asked.answers.pop(0) if asked.answers else b"y\n"

    monkeypatch.setattr(guard, "ask", ask)
    return asked


class Picker(list):
    choice: str | None = None

    def __call__(self, rows, *options, env=None):
        self.append((rows, options))
        if self.choice is None:
            raise subprocess.CalledProcessError(130, ["fzf"])
        return self.choice


@pytest.fixture
def picker(monkeypatch):
    fake = Picker()
    monkeypatch.setattr(target_command, "fzf", fake)
    return fake


@pytest.fixture
def typed(monkeypatch):
    def type_(text):
        monkeypatch.setattr(sys, "stdin", io.StringIO(text))

    type_("")
    return type_
