import os
import subprocess
from pathlib import Path

import pytest

from gcp_cli.runner import PYTHON, ROOT

LOGIN = (ROOT / "run.sh", "gcloud", "auth", "login", "--no-launch-browser")
ADC = (ROOT / "run.sh", "gcloud", "auth", "application-default", "login", "--no-launch-browser")


def test_entrypoint_uses_home_project_and_preserves_arguments_errors_and_exit(tmp_path):
    stub = tmp_path / "uv"
    stub.write_text(
        '#!/bin/sh\nprintf "%s\\n" "$DOCKER_CLI_HINTS" "$@"\necho "task failed" >&2\nexit 7\n'
    )
    stub.chmod(0o700)
    entrypoint = ROOT.parent / "home/.local/bin/gcp"
    result = subprocess.run(
        [entrypoint, "build-trigger", "my trigger"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
        env={**os.environ, "PATH": f"{tmp_path}:/usr/bin:/bin", "DOCKER_CLI_HINTS": "true"},
    )
    assert result.returncode == 7
    assert result.stderr.strip() == "task failed"
    assert result.stdout.splitlines() == [
        "false",
        "run",
        "--locked",
        "--no-dev",
        "--project",
        str(Path.home() / "dotfiles/gcp"),
        "gcp",
        "build-trigger",
        "my trigger",
    ]


def test_help_lists_only_gcp_commands(cli, commands):
    output = cli().stdout
    assert "sql-mysql-client" in output
    assert "sync" not in output
    assert "gcs-bucket" not in output
    cli("sync", code=2)
    commands.assert_not_called()


@pytest.mark.parametrize(
    "args,expected",
    [
        (("login",), [LOGIN]),
        (("login_adc",), [ADC]),
        (("login", "--adc"), [LOGIN, ADC]),
    ],
)
def test_login_order(cli, commands, args, expected):
    cli(*args)
    assert [call.args[0] for call in commands.call_args_list] == expected


def test_failed_login_skips_adc(cli, commands):
    commands.return_value.returncode = 3
    cli("login", "--adc", code=3)
    commands.assert_called_once()
    assert commands.call_args.args[0] == LOGIN


def test_dev_uses_callers_working_directory_and_returns_status(
    cli, commands, monkeypatch, tmp_path
):
    work = tmp_path / "my work"
    work.mkdir()
    monkeypatch.chdir(work)
    commands.return_value.returncode = 3
    cli("dev", code=3)
    assert commands.call_args.args[0] == (ROOT / "run.sh", "bash")
    assert commands.call_args.kwargs["cwd"] == work


@pytest.mark.parametrize(
    "args,module,worker_args",
    [
        (("gke",), "gke", ("auth",)),
        (("gke-network",), "gke", ("network",)),
        (("gke-network", "--dry-run"), "gke", ("network", "--dry-run")),
        (("build-trigger", "my trigger"), "build", ("build-trigger", "my trigger")),
        (
            ("build-trigger", "example", "--substitutions=_ENV=dev,_MESSAGE=two words"),
            "build",
            ("build-trigger", "example", "_ENV=dev,_MESSAGE=two words"),
        ),
    ],
)
def test_worker_uses_project_directory_and_preserves_arguments(
    cli, commands, args, module, worker_args
):
    cli(*args)
    commands.assert_called_once()
    assert commands.call_args.args[0] == (
        ROOT / "run.sh",
        PYTHON,
        "-B",
        "-m",
        f"src.gcp_cli.workers.{module}",
        *worker_args,
    )
    assert commands.call_args.kwargs["cwd"] == ROOT


@pytest.mark.parametrize(
    "args", [("build-trigger",), ("pubsub-listen",), ("gke-network", "--dryrun")]
)
def test_invalid_worker_arguments_stop_before_container(cli, commands, args):
    cli(*args, code=2)
    commands.assert_not_called()


def test_reset_refuses_while_credentials_are_in_use(cli, commands):
    commands.return_value.stdout = "running-proxy\n"
    result = cli("reset-credentials", code=1)
    assert "Credentials are in use" in result.stderr
    commands.assert_called_once()
    assert commands.call_args.args[0] == (
        "docker",
        "ps",
        "--all",
        "--quiet",
        "--filter",
        "volume=gcloud_config",
        "--filter",
        "volume=kube_config",
    )


def test_failed_volume_inspection_stops_reset(cli, commands):
    commands.return_value.returncode = 7
    cli("reset-credentials", code=7)
    commands.assert_called_once()


def test_listener_replaces_host_process_to_receive_signals(cli, monkeypatch):
    calls = []
    monkeypatch.setattr(os, "execv", lambda path, args: calls.append((Path.cwd(), path, args)))
    topic = "projects/example/topics/events"
    cli("pubsub-listen", topic)
    assert calls == [
        (ROOT, ROOT / "run.sh", ["run.sh", PYTHON, "-B", "-m", "src.gcp_cli.workers.pubsub", topic])
    ]
