import os
from types import SimpleNamespace
from unittest.mock import Mock

import pytest
import typer
from typer.testing import CliRunner

from gcp_cli.cli import app
from gcp_cli.delete import cli as deletion

TARGETS = ["project", "default-network", "artifacts", "pubsub", "secretmanager", "cloudrun"]
COMMANDS = [
    *([name] for name in TARGETS),
    ["gcs-object", "gs://bucket/some files"],
    ["gcs-prefix", "gs://bucket/some files/"],
    ["gcs-bucket", "gs://bucket"],
]


@pytest.fixture
def dispatch(monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    worker = Mock()
    monkeypatch.setattr(deletion, "worker", worker)
    return worker


def invoke(*args, code=0):
    result = CliRunner().invoke(deletion.app, list(args), catch_exceptions=False)
    assert result.exit_code == code, result.output
    return result.output


def test_delete_commands_are_only_available_separately(cli, dispatch):
    help_text = invoke()
    assert "gcp use" in help_text and "DELETE_ENABLED=ON" in help_text
    assert "--target" not in help_text and "sql-backup" not in help_text
    ordinary = typer.main.get_command(app).commands
    for args in COMMANDS:
        name = args[0]
        assert name in help_text
        assert "--execute" in invoke(name, "--help")
        assert name not in ordinary
        cli(*args, code=2)
    cli("-C", "delete", "gcs-object", "gs://bucket/key", code=2)
    dispatch.assert_not_called()


@pytest.mark.parametrize("args", COMMANDS)
def test_preview_uses_only_selected_target_and_preserves_status(args, dispatch, monkeypatch):
    monkeypatch.setenv("usage_execute", "true")
    monkeypatch.setenv("usage_target", "other")
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    dispatch.side_effect = typer.Exit(7)
    invoke(*args, code=7)
    assert os.environ["GCP_TARGET"] == "foo-dev"
    dispatch.assert_called_once_with("delete", *args)


@pytest.mark.parametrize("args", COMMANDS)
def test_unset_target_and_project_overrides_stop_before_docker(args, dispatch, monkeypatch):
    monkeypatch.delenv("GCP_TARGET")
    assert "gcp use" in invoke(*args, code=2)
    monkeypatch.setenv("GCP_TARGET", "dev")
    for key in ("CLOUDSDK_CORE_PROJECT", "CLOUDSDK_ACTIVE_CONFIG_NAME"):
        monkeypatch.setenv(key, "other")
        assert "Unset CLOUDSDK_CORE_PROJECT" in invoke(*args, code=2)
        monkeypatch.delenv(key)
    dispatch.assert_not_called()


@pytest.mark.parametrize(
    "args",
    [
        ["sql-backup"],
        ["gcs-*"],
        ["--all"],
        ["gcs-object"],
        ["gcs-prefix", "file"],
        ["gcs-object", "gs://bucket/key", ":::", "gcs-prefix", "gs://bucket/tmp/"],
        ["gcs-prefix", "--execute", "gs://bucket/tmp/"],
        ["--", "project"],
        ["project", "--execute", "--execute"],
    ],
)
def test_refuses_patterns_chaining_and_misplaced_flags(args, dispatch):
    invoke(*args, code=2)
    dispatch.assert_not_called()


@pytest.mark.parametrize("args", COMMANDS)
def test_rejects_unknown_arguments(args, dispatch):
    for extra in (
        "--target=other",
        "--execute=false",
        "--yes",
        "--force",
        "gs://bucket/extra",
        "other-project",
        "--",
    ):
        assert "Error" in invoke(*args, extra, code=2)
    dispatch.assert_not_called()


@pytest.mark.parametrize("args", COMMANDS)
def test_requires_terminal_for_both_streams_before_dispatch(args, dispatch, monkeypatch):
    terminal = SimpleNamespace(stdin=Mock(), stdout=Mock())
    monkeypatch.setattr(deletion, "sys", terminal)
    for stdin, stdout in [(False, True), (True, False)]:
        terminal.stdin.isatty.return_value = stdin
        terminal.stdout.isatty.return_value = stdout
        assert "requires a terminal" in invoke(*args, "--execute", code=2)
    dispatch.assert_not_called()
    terminal.stdin.isatty.return_value = terminal.stdout.isatty.return_value = True
    invoke(*args, "--execute")
    dispatch.assert_called_once_with("delete", *args, "--execute")
