import os
import re
from types import SimpleNamespace

import pytest

from gcp_cli.commands.delete import guard
from gcp_cli.runner import ROOT

from .fake import Reply

TARGET_TASKS = (
    "project",
    "default-network",
    "artifacts",
    "pubsub",
    "secretmanager",
    "cloudrun",
)
GCS = {
    "object": "gs://bucket/some files",
    "prefix": "gs://bucket/some files/",
    "bucket": "gs://bucket",
}
AUTH = (
    "gcloud",
    "auth",
    "list",
    "--filter=status:ACTIVE",
    "--format=value(account)",
)
SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")


class Records(list):
    def handler(self, code=0, stdout=""):
        def record(args, options):
            self.append((os.getcwd(), os.environ.get("GCP_TARGET"), args))
            return Reply(stdout, code)

        return record


@pytest.fixture
def records(fake_cloud):
    calls = Records()
    fake_cloud.on("gcloud", handler=calls.handler())
    return calls


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch, tmp_path):
    for name in ("dev", "stg", "foo-dev"):
        write_target(name, DELETE_ENABLED="ON")
    monkeypatch.setenv("GCP_TARGET", "dev")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    (tmp_path / "elsewhere").mkdir()
    monkeypatch.chdir(tmp_path / "elsewhere")


def signed_in(fake_cloud, records):
    fake_cloud.on(*AUTH, handler=records.handler(stdout="user@example.com\n"))
    fake_cloud.on(
        "gcloud",
        "projects",
        "describe",
        handler=records.handler(stdout="demo-project\t123\n"),
    )
    fake_cloud.on(
        "gcloud", "storage", "buckets", handler=records.handler(stdout="123\n")
    )


def listed(pattern, text):
    return re.search(pattern, text, re.MULTILINE)


def test_only_delete_lists_deletion_tasks(fake_cloud, gcp, capsys):
    assert gcp() == 0
    assert listed(r"^  delete\s", capsys.readouterr().out)
    assert gcp("delete") == 0
    out = capsys.readouterr().out
    for task in ("gcs-object", "gcs-prefix", "gcs-bucket", *TARGET_TASKS):
        assert listed(f"^  {task}\\s", out)
    assert "gcp use" in out
    assert "DELETE_ENABLED=ON" in out
    assert "--target" not in out
    assert "sql backup" not in out
    assert gcp() == 0
    assert not listed(
        "^  (gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|secretmanager|cloudrun)\\s",
        capsys.readouterr().out,
    )
    assert gcp("gcs-object", "gs://bucket/key") != 0
    for task in TARGET_TASKS:
        assert gcp(task, "delete") == 2
    capsys.readouterr()
    assert gcp("pubsub", "--help") == 0
    out = capsys.readouterr().out
    assert "listen" in out
    assert "--execute" not in out
    assert (
        gcp(
            "-C",
            str(ROOT / "src/gcp_cli/commands/delete"),
            "gcs-object",
            "gs://bucket/key",
        )
        == 2
    )
    assert gcp("delete", "gcs-prefix", "--help") == 0
    for task in TARGET_TASKS:
        capsys.readouterr()
        assert gcp("delete", task, "--help") == 0
        out = capsys.readouterr().out
        assert f"gcp delete {task}" in out
        assert "--execute" in out
    assert not fake_cloud.calls


@pytest.mark.parametrize(
    "args",
    (
        ("sql",),
        ("gcs-*",),
        ("--all",),
        ("gcs-object", "gs://bucket/key", ":::", "gcs-prefix", "gs://bucket/path/"),
    ),
)
def test_deletion_refuses_ordinary_tasks_patterns_and_chained_tasks(
    fake_cloud, gcp, args
):
    assert gcp("delete", *args) == 2
    assert not fake_cloud.calls


@pytest.mark.parametrize("mode", GCS)
def test_gcs_tasks_preview_exactly_one_uri_using_the_selected_target_and_propagate_failures(
    fake_cloud, gcp, records, mode
):
    fake_cloud.on("gcloud", handler=records.handler(code=7))
    signed_in(fake_cloud, records)
    uri = GCS[mode]
    assert gcp("delete", f"gcs-{mode}", uri) == 7
    directory, target, args = records[-1]
    assert (directory, target, args[:2]) == (str(ROOT), "dev", ("gcloud", "storage"))
    assert args.count(uri + ("**" if mode == "prefix" else "")) == 1
    assert args[-3:] == SCOPE


@pytest.mark.parametrize("task", TARGET_TASKS)
def test_target_only_tasks_preview_the_selected_target_without_a_uri_and_propagate_failures(
    fake_cloud, gcp, records, monkeypatch, task
):
    fake_cloud.on("gcloud", handler=records.handler(code=7))
    monkeypatch.setenv("GCP_TARGET", "stg")
    assert gcp("delete", task) == 7
    assert records == [(str(ROOT), "stg", AUTH)]


def assert_delete_unavailable(fake_cloud, gcp, capsys, monkeypatch, target):
    monkeypatch.setenv("GCP_TARGET", target)
    monkeypatch.setenv("DELETE_ENABLED", "ON")
    assert gcp("--help") == 0
    assert not listed(r"^  delete\s", capsys.readouterr().out)
    for args in ([], ["--help"], ["project"], ["project", "--execute"]):
        assert gcp("delete", *args) == 2
        assert "No such command 'delete'" in capsys.readouterr().err
    assert not fake_cloud.calls


@pytest.mark.parametrize("value", ("", "OFF", "on", "true", "1", None))
def test_only_on_registers_delete(fake_cloud, gcp, capsys, monkeypatch, home, value):
    path = home / ".config/gcp/dev.env"
    path.write_text("" if value is None else f"DELETE_ENABLED={value}\n")
    assert_delete_unavailable(fake_cloud, gcp, capsys, monkeypatch, "dev")
    monkeypatch.setenv("GCP_TARGET", "stg")
    assert gcp("--help") == 0
    assert "delete" in capsys.readouterr().out


@pytest.mark.parametrize("target", ("", "missing", "../dev", "invalid"))
def test_unavailable_target_hides_delete(
    fake_cloud, gcp, capsys, monkeypatch, home, target
):
    (home / ".config/gcp/invalid.env").write_bytes(b"DELETE_ENABLED=ON\n\xff")
    assert_delete_unavailable(fake_cloud, gcp, capsys, monkeypatch, target)


@pytest.mark.parametrize(
    "args",
    (
        ("gcs-object", "--target", "other", "gs://bucket/key"),
        *((task, "--target", "other") for task in TARGET_TASKS),
    ),
)
def test_deletion_refuses_target_flags(fake_cloud, gcp, args):
    assert gcp("delete", *args) != 0
    assert not fake_cloud.calls


def test_preview_uses_the_target_despite_exported_sdk_settings(
    fake_cloud, gcp, records, capsys, monkeypatch
):
    signed_in(fake_cloud, records)
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "other")
    monkeypatch.setenv("CLOUDSDK_ACTIVE_CONFIG_NAME", "other")
    assert gcp("delete", "gcs-object", "gs://bucket/key") == 0
    assert "Project: demo-project" in capsys.readouterr().out


@pytest.mark.parametrize(
    "extra",
    ("--execute=false", "--yes", "--force", "gs://bucket/other", "other-project"),
)
@pytest.mark.parametrize(
    "args", (("gcs-object", "gs://bucket/key"), *((task,) for task in TARGET_TASKS))
)
def test_deletion_rejects_extra_arguments_including_execute_false(
    fake_cloud, gcp, capsys, args, extra
):
    assert gcp("delete", *args, extra) == 2
    assert "Error:" in capsys.readouterr().err
    assert not fake_cloud.calls


EXECUTE = (
    ("gcs-prefix", "gs://bucket/path/"),
    ("gcs-bucket", "gs://bucket/"),
    *((task,) for task in TARGET_TASKS),
)


class Stream:
    def __init__(self, tty):
        self.tty = tty

    def isatty(self):
        return self.tty


@pytest.mark.parametrize("ttys", ((False, True), (True, False)))
@pytest.mark.parametrize("args", EXECUTE)
def test_execute_refuses_piped_confirmation_and_hidden_previews_before_running_cloud_commands(
    fake_cloud, gcp, capsys, monkeypatch, args, ttys
):
    stdin, stdout = map(Stream, ttys)
    streams = SimpleNamespace(stdin=stdin, stdout=stdout)
    monkeypatch.setattr(guard, "sys", streams)
    assert gcp("delete", *args, "--execute", tty=True) == 1
    assert "requires an interactive terminal" in capsys.readouterr().err
    assert not fake_cloud.calls


@pytest.mark.parametrize("args", EXECUTE)
def test_an_explicit_execute_in_a_terminal_still_requires_a_verified_account(
    gcp, records, capsys, monkeypatch, prompts, args
):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    assert gcp("delete", *args, "--execute", tty=True) == 1
    assert "No active account" in capsys.readouterr().err
    assert records == [(str(ROOT), "foo-dev", AUTH)]
    assert not prompts


@pytest.mark.parametrize("change", ("project", "account", "permission"))
def test_deletion_rechecks_the_target_and_account_after_confirmation(
    fake_cloud, gcp, capsys, prompts, change
):
    previewed = []

    def environment(args, options):
        project, enabled = "demo-project", "ON"
        if previewed and change == "project":
            project = "other-project"
        if previewed and change == "permission":
            enabled = "OFF"
        return Reply(f"CLOUDSDK_CORE_PROJECT={project}\0DELETE_ENABLED={enabled}\0")

    def account(args, options):
        changed = previewed and change == "account"
        return Reply("other@example.com\n" if changed else "user@example.com\n")

    def describe(args, options):
        previewed.append(args)
        return Reply("demo-project\t123\tACTIVE\tDemo\n")

    fake_cloud.on("printenv", "-0", handler=environment)
    fake_cloud.on(*AUTH, handler=account)
    fake_cloud.on("gcloud", "projects", "describe", handler=describe)
    prompts.answers = [b"demo-project\n", b"y\n"]
    assert gcp("delete", "project", "--execute", tty=True) == 1
    assert "[y/N]" in prompts[-1]
    message = (
        "DELETE_ENABLED=ON" if change == "permission" else "target or account changed"
    )
    assert message in capsys.readouterr().err
    assert not fake_cloud.commands("delete")
