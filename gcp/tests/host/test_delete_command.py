import os
import re
import shutil
from pathlib import Path

import pytest

from ..support import ROOT, run, stub, terminal

target_tasks = [
    "project",
    "default-network",
    "artifacts",
    "pubsub",
    "secretmanager",
    "cloudrun",
]


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("PATH", f"{ROOT.parent}/home/.local/bin:{os.environ['PATH']}")
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    monkeypatch.delenv("CLOUDSDK_ACTIVE_CONFIG_NAME", raising=False)
    (Path.home() / "dotfiles/gcp").mkdir(parents=True, exist_ok=True)
    (tmp_path / "elsewhere").mkdir(parents=True, exist_ok=True)
    shutil.copytree(
        cli,
        Path.home() / "dotfiles/gcp",
        symlinks=True,
        dirs_exist_ok=True,
        ignore=shutil.ignore_patterns("home", "elsewhere"),
    )
    stub(
        Path.home() / "dotfiles/gcp/run.sh",
        r"""#!/bin/sh
pwd -P >"$HOME/call"
printf '%s\n' "$GCP_TARGET" "$@" >>"$HOME/call"
if [ "$1" = printenv ]; then
  printf 'CLOUDSDK_CORE_PROJECT=demo-project\0DELETE_ENABLED=ON\0'
  exit
fi
if [ "${STUB_GCS:-}" = 1 ]; then
  case "$2 $3" in
    'auth list') echo user@example.com; exit ;;
    'projects describe') printf 'demo-project\t123\n'; exit ;;
    'storage buckets') echo 123; exit ;;
  esac
fi
exit "${STUB_STATUS:-0}"
""",
    )
    monkeypatch.chdir(f"{tmp_path}/elsewhere")


def test_only_the_separate_delete_command_lists_deletion_tasks(monkeypatch):
    monkeypatch.delenv("GCP_TARGET", raising=False)
    result = run("google_cloud_platform_delete")
    assert "gcs-object" in result.stdout
    assert "gcs-prefix" in result.stdout
    assert "gcs-bucket" in result.stdout
    for task in target_tasks:
        assert re.search(f"^  {task}\\s", result.stdout, re.MULTILINE)
        assert f"{task} [--execute]" in result.stdout
    assert "gcp use" in result.stdout
    assert "DELETE_ENABLED=ON" in result.stdout
    assert "--target" not in result.stdout
    assert "sql backup" not in result.stdout
    result = run("gcp")
    assert not re.search(
        "^  (gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|secretmanager|cloudrun)\\s",
        result.stdout,
        re.MULTILINE,
    )
    result = run("gcp", "gcs-object", "gs://bucket/key", code=None)
    for task in target_tasks:
        run("gcp", task, "delete", code=2)
    result = run("gcp", "pubsub", "--help")
    assert "listen" in result.stdout
    assert "--execute" not in result.stdout
    run(
        "gcp",
        "-C",
        f"{Path.home() / 'dotfiles/gcp'}/delete",
        "gcs-object",
        "gs://bucket/key",
        code=2,
    )
    result = run("google_cloud_platform_delete", "gcs-prefix", "--help")
    for task in target_tasks:
        result = run("google_cloud_platform_delete", task, "--help")
        assert f"{task} [--execute]" in result.stdout
    assert not (Path.home() / "call").exists()


def test_deletion_refuses_ordinary_tasks_patterns_and_chained_tasks():
    for name in ["sql", "gcs-*", "--all"]:
        run("google_cloud_platform_delete", name, code=2)
    run(
        "google_cloud_platform_delete",
        "gcs-object",
        "gs://bucket/key",
        ":::",
        "gcs-prefix",
        "gs://bucket/path/",
        code=2,
    )
    assert not (Path.home() / "call").exists()


def test_gcs_tasks_preview_exactly_one_uri_using_the_selected_target_and_propagate_failures():
    for mode in ["object", "prefix", "bucket"]:
        uri = {
            "object": "gs://bucket/some files",
            "prefix": "gs://bucket/some files/",
            "bucket": "gs://bucket",
        }[mode]
        run(
            "google_cloud_platform_delete",
            f"gcs-{mode}",
            uri,
            code=7,
            STUB_STATUS="7",
            STUB_GCS="1",
        )
        args = (Path.home() / "call").read_text().splitlines()
        assert args[:4] == [
            str(Path.home() / "dotfiles/gcp"),
            "dev",
            "gcloud",
            "storage",
        ]
        assert args.count(uri + ("**" if mode == "prefix" else "")) == 1
        assert args[-3:] == [
            "--project=demo-project",
            "--account=user@example.com",
            "--quiet",
        ]


def test_target_only_tasks_preview_the_selected_target_without_a_uri_and_propagate_failures():
    for task in target_tasks:
        run(
            "google_cloud_platform_delete",
            task,
            code=7,
            GCP_TARGET="stg",
            STUB_STATUS="7",
        )
        assert (Path.home() / "call").read_text().splitlines() == [
            str(Path.home() / "dotfiles/gcp"),
            "stg",
            "gcloud",
            "auth",
            "list",
            "--filter=status:ACTIVE",
            "--format=value(account)",
        ]


def test_deletion_stops_before_docker_and_points_to_gcp_use_without_a_selected_target(
    monkeypatch,
):
    monkeypatch.delenv("GCP_TARGET", raising=False)
    result = run(
        "google_cloud_platform_delete", "gcs-object", "gs://bucket/key", code=2
    )
    assert "gcp use" in result.stdout
    for task in target_tasks:
        result = run("google_cloud_platform_delete", task, code=2, GCP_TARGET="")
        assert "gcp use" in result.stdout
    assert not (Path.home() / "call").exists()


def test_deletion_refuses_target_project_and_configuration_overrides():
    run(
        "google_cloud_platform_delete",
        "gcs-object",
        "--target",
        "other",
        "gs://bucket/key",
        code=None,
    )
    run(
        "google_cloud_platform_delete",
        "gcs-object",
        "gs://bucket/key",
        code=None,
        CLOUDSDK_CORE_PROJECT="other",
    )
    run(
        "google_cloud_platform_delete",
        "gcs-object",
        "gs://bucket/key",
        code=None,
        CLOUDSDK_ACTIVE_CONFIG_NAME="other",
    )
    for task in target_tasks:
        run("google_cloud_platform_delete", task, "--target", "other", code=None)
        run(
            "google_cloud_platform_delete",
            task,
            code=None,
            CLOUDSDK_CORE_PROJECT="other",
        )
        run(
            "google_cloud_platform_delete",
            task,
            code=None,
            CLOUDSDK_ACTIVE_CONFIG_NAME="other",
        )
    assert not (Path.home() / "call").exists()


def test_deletion_rejects_extra_arguments_including_execute_false():
    for arg in [
        "--execute=false",
        "--yes",
        "--force",
        "gs://bucket/other",
        "other-project",
    ]:
        result = run(
            "google_cloud_platform_delete",
            "gcs-object",
            "gs://bucket/key",
            arg,
            code=None,
        )
        assert "Usage:" in result.stdout
        for task in target_tasks:
            result = run("google_cloud_platform_delete", task, arg, code=None)
            assert "Usage:" in result.stdout
    assert not (Path.home() / "call").exists()


def test_execute_refuses_piped_confirmation_and_hidden_previews_before_starting_docker():
    commands = [
        "google_cloud_platform_delete gcs-prefix gs://bucket/path/ --execute",
        "google_cloud_platform_delete gcs-bucket gs://bucket/ --execute",
    ]
    commands.extend(
        f"google_cloud_platform_delete {task} --execute" for task in target_tasks
    )
    for cmd in commands:
        output = terminal("sh", "-c", f"echo yes | {cmd}", code=None)
        assert "requires an interactive terminal" in output
        output = terminal("sh", "-c", f"{cmd} >/dev/null", code=None)
        assert "requires an interactive terminal" in output
    assert not (Path.home() / "call").exists()


def test_an_explicit_execute_in_a_terminal_still_requires_a_verified_account():
    for task in [
        *target_tasks,
        "gcs-prefix gs://bucket/path/",
        "gcs-bucket gs://bucket/",
    ]:
        output = terminal(
            "sh",
            "-c",
            f"google_cloud_platform_delete {task} --execute",
            GCP_TARGET="foo-dev",
            code=1,
        )
        assert "No active account" in output
        assert (Path.home() / "call").read_text().splitlines() == [
            str(Path.home() / "dotfiles/gcp"),
            "foo-dev",
            "gcloud",
            "auth",
            "list",
            "--filter=status:ACTIVE",
            "--format=value(account)",
        ]


@pytest.mark.parametrize("change", ["project", "account", "permission"])
def test_deletion_rechecks_the_target_and_account_after_confirmation(change):
    stub(
        Path.home() / "dotfiles/gcp/run.sh",
        r"""#!/bin/sh
printf '%s\n' "$*" >>"$HOME/calls"
case "$1 $2 $3" in
  'printenv -0 ')
    project=demo-project
    enabled=ON
    if [ -f "$HOME/previewed" ]; then
      [ "$CHANGE" = project ] && project=other-project
      [ "$CHANGE" = permission ] && enabled=OFF
    fi
    printf 'CLOUDSDK_CORE_PROJECT=%s\0DELETE_ENABLED=%s\0' "$project" "$enabled" ;;
  'gcloud auth list')
    if [ -f "$HOME/previewed" ] && [ "$CHANGE" = account ]; then
      echo other@example.com
    else
      echo user@example.com
    fi ;;
  'gcloud projects describe')
    touch "$HOME/previewed"
    printf 'demo-project\t123\tACTIVE\tDemo\n' ;;
  *) exit 7 ;;
esac
""",
    )
    result = terminal(
        "google_cloud_platform_delete",
        "project",
        "--execute",
        answers=["demo-project", "y"],
        CHANGE=change,
        code=1,
    )
    assert "[y/N]" in result
    assert (
        "DELETE_ENABLED=ON" if change == "permission" else "target or account changed"
    ) in result
    assert "projects delete" not in (Path.home() / "calls").read_text()
