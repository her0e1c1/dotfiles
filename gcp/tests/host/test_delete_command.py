import re
from pathlib import Path

import pytest

from ..support import run, stub, terminal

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
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    monkeypatch.delenv("CLOUDSDK_ACTIVE_CONFIG_NAME", raising=False)
    (tmp_path / "elsewhere").mkdir()
    targets = Path.home() / ".config/gcp"
    targets.mkdir(parents=True)
    for name in ("dev", "stg", "foo-dev"):
        (targets / f"{name}.env").write_text(
            "GOOGLE_CLOUD_PROJECT=demo-project\nDELETE_ENABLED=ON\n"
        )
    stub(
        Path.home() / "dotfiles/gcp/cloud",
        r"""#!/bin/sh
touch "$HOME/cloud-called"
if [ "$1" = printenv ]; then
  printf 'CLOUDSDK_CORE_PROJECT=demo-project\0DELETE_ENABLED=ON\0'
  exit
fi
pwd -P >"$HOME/call"
printf '%s\n' "$GCP_TARGET" "$@" >>"$HOME/call"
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


def test_only_delete_lists_deletion_tasks():
    assert re.search(r"^  delete\s", run("gcp").stdout, re.MULTILINE)
    result = run("gcp", "delete")
    assert "gcs-object" in result.stdout
    assert "gcs-prefix" in result.stdout
    assert "gcs-bucket" in result.stdout
    for task in target_tasks:
        assert re.search(f"^  {task}\\s", result.stdout, re.MULTILINE)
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
        f"{(Path.home() / 'dotfiles/gcp').resolve()}/src/gcp_cli/delete",
        "gcs-object",
        "gs://bucket/key",
        code=2,
    )
    result = run("gcp", "delete", "gcs-prefix", "--help")
    for task in target_tasks:
        result = run("gcp", "delete", task, "--help")
        assert f"gcp delete {task}" in result.stdout
        assert "--execute" in result.stdout
    assert not (Path.home() / "call").exists()


def test_deletion_refuses_ordinary_tasks_patterns_and_chained_tasks():
    for name in ["sql", "gcs-*", "--all"]:
        run("gcp", "delete", name, code=2)
    run(
        "gcp",
        "delete",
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
            "gcp",
            "delete",
            f"gcs-{mode}",
            uri,
            code=7,
            STUB_STATUS="7",
            STUB_GCS="1",
        )
        args = (Path.home() / "call").read_text().splitlines()
        assert args[:4] == [
            str((Path.home() / "dotfiles/gcp").resolve()),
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
            "gcp",
            "delete",
            task,
            code=7,
            GCP_TARGET="stg",
            STUB_STATUS="7",
        )
        assert (Path.home() / "call").read_text().splitlines() == [
            str((Path.home() / "dotfiles/gcp").resolve()),
            "stg",
            "gcloud",
            "auth",
            "list",
            "--filter=status:ACTIVE",
            "--format=value(account)",
        ]


@pytest.mark.parametrize("value", ["", "OFF", "on", "true", "1", None])
def test_only_on_registers_delete(value):
    path = Path.home() / ".config/gcp/dev.env"
    path.write_text("" if value is None else f"DELETE_ENABLED={value}\n")
    assert_delete_unavailable("dev")
    assert "delete" in run("gcp", "--help", GCP_TARGET="stg").stdout


def test_delete_visibility_uses_compose_interpolation_and_rejects_malformed_files():
    path = Path.home() / ".config/gcp/dev.env"
    path.write_text('SWITCH=ON\nDELETE_ENABLED="${SWITCH}" # enabled\n')
    assert re.search(
        r"^  delete\s", run("gcp", "--help", DELETE_ENABLED="OFF").stdout, re.MULTILINE
    )
    path.write_text('DELETE_ENABLED=ON\nMYSQL_PWD="unclosed\n')
    assert_delete_unavailable("dev")


@pytest.mark.parametrize("target", ["", "missing", "../dev", "invalid"])
def test_unavailable_target_hides_delete(target):
    (Path.home() / ".config/gcp/invalid.env").write_bytes(b"DELETE_ENABLED=ON\n\xff")
    assert_delete_unavailable(target)


def assert_delete_unavailable(target):
    env = {"GCP_TARGET": target, "DELETE_ENABLED": "ON"}
    assert not re.search(
        r"^  delete\s", run("gcp", "--help", **env).stdout, re.MULTILINE
    )
    for args in [[], ["--help"], ["project"], ["project", "--execute"]]:
        result = run("gcp", "delete", *args, code=2, **env)
        assert "No such command 'delete'" in result.stdout
    assert not (Path.home() / "call").exists()
    assert not (Path.home() / "cloud-called").exists()


def test_deletion_refuses_target_flags():
    run(
        "gcp",
        "delete",
        "gcs-object",
        "--target",
        "other",
        "gs://bucket/key",
        code=None,
    )
    for task in target_tasks:
        run("gcp", "delete", task, "--target", "other", code=None)
    assert not (Path.home() / "call").exists()


def test_preview_uses_the_target_despite_exported_sdk_settings():
    result = run(
        "gcp",
        "delete",
        "gcs-object",
        "gs://bucket/key",
        STUB_GCS="1",
        CLOUDSDK_CORE_PROJECT="other",
        CLOUDSDK_ACTIVE_CONFIG_NAME="other",
    )
    assert "Project: demo-project" in result.stdout


def test_deletion_rejects_extra_arguments_including_execute_false():
    for arg in [
        "--execute=false",
        "--yes",
        "--force",
        "gs://bucket/other",
        "other-project",
    ]:
        for args in [
            ("gcs-object", "gs://bucket/key"),
            *((task,) for task in target_tasks),
        ]:
            result = run("gcp", "delete", *args, arg, code=2)
            assert "Error:" in result.stdout
    assert not (Path.home() / "call").exists()


def test_execute_refuses_piped_confirmation_and_hidden_previews_before_running_cloud_commands():
    commands = [
        "gcp delete gcs-prefix gs://bucket/path/ --execute",
        "gcp delete gcs-bucket gs://bucket/ --execute",
    ]
    commands.extend(f"gcp delete {task} --execute" for task in target_tasks)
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
            f"gcp delete {task} --execute",
            GCP_TARGET="foo-dev",
            code=1,
        )
        assert "No active account" in output
        assert (Path.home() / "call").read_text().splitlines() == [
            str((Path.home() / "dotfiles/gcp").resolve()),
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
        Path.home() / "dotfiles/gcp/cloud",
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
        "gcp",
        "delete",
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
