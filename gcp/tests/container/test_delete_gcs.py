import os
import re
from pathlib import Path

import pytest

from ..support import assert_ordered, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv("OWNER", "123")
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  "storage buckets describe "*) echo "$OWNER" ;;
  "projects describe demo-project "*) echo "${PROJECT_NUMBER-123}" ;;
  "config get-value account") echo user@example.com ;;
  "storage rm "*) ;;
  "storage ls "* | "storage objects describe "*) echo listed-object; exit "${LIST_STATUS:-0}" ;;
  *) exit 64 ;;
esac
""",
    )


def test_only_on_permits_a_preview_or_deletion_to_contact_cloud_storage(monkeypatch):
    for value in ["", "OFF", "on", "true", "1"]:
        monkeypatch.setenv("DELETE_ENABLED", value)
        result = run("src/delete/gcs.py", "object", "gs://my-bucket/key", code=1)
        assert "DELETE_ENABLED=ON" in result.stdout
        output = terminal(
            "src/delete/gcs.py",
            "object",
            "gs://my-bucket/key",
            "--execute",
            answers=["y"],
            code=1,
        )
        assert "DELETE_ENABLED=ON" in output
    assert not Path(os.environ["CALLS"]).exists()


def test_each_mode_previews_its_own_selection_and_deletes_nothing():
    for mode, uri, listing in [
        (
            "object",
            "gs://my-bucket/tmp/a",
            "objects describe gs://my-bucket/tmp/a --format=value(storage_url)",
        ),
        ("prefix", "gs://my-bucket/tmp/", "ls gs://my-bucket/tmp/**"),
        ("bucket", "gs://my-bucket", "ls --all-versions --recursive gs://my-bucket"),
    ]:
        Path(os.environ["CALLS"]).write_text("")
        result = run("src/delete/gcs.py", mode, uri, GCP_TARGET="prod")
        assert_ordered(
            result.stdout,
            "listed-object",
            "Target: prod   Project: demo-project   Account: user@example.com",
            "Dry run",
        )
        assert (
            f"storage {listing}" in Path(os.environ["CALLS"]).read_text().splitlines()
        )
        assert "storage rm" not in Path(os.environ["CALLS"]).read_text()


def test_each_mode_deletes_its_own_selection_after_y():
    for mode, uri, removal in [
        ("object", "gs://my-bucket/tmp/a", "rm gs://my-bucket/tmp/a"),
        ("prefix", "gs://my-bucket/tmp/", "rm gs://my-bucket/tmp/**"),
        ("bucket", "gs://my-bucket/", "rm --recursive gs://my-bucket/"),
    ]:
        output = terminal("src/delete/gcs.py", mode, uri, "--execute", answers=["y"])
        assert f"Delete {mode} {uri}? [y/N]" in output
        assert (
            Path(os.environ["CALLS"]).read_text().splitlines()[-1]
            == f"storage {removal}"
        )


def test_a_uri_that_does_not_match_the_mode_is_refused_before_any_request():
    for path in ["", "/", "//tmp/", "/tmp", "/*/", "/tmp?/", "/[x]/"]:
        run("src/delete/gcs.py", "prefix", f"gs://my-bucket{path}", code=1)
    for path in ["", "/", "/tmp/", "/tmp/*", "/tmp/a#12"]:
        run("src/delete/gcs.py", "object", f"gs://my-bucket{path}", code=1)
    for path in ["//", "/tmp", "*", "#10"]:
        run("src/delete/gcs.py", "bucket", f"gs://my-bucket{path}", code=1)
    assert not Path(os.environ["CALLS"]).exists()


def test_execution_requires_a_selected_target_regardless_of_its_name():
    output = terminal(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        code=1,
        GCP_TARGET="",
    )
    assert "No target selected" in output
    assert not Path(os.environ["CALLS"]).exists()
    output = terminal(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        answers=["Y"],
        GCP_TARGET="prod",
    )
    assert_ordered(output, "Target: prod", "Delete prefix gs://my-bucket/tmp/? [y/N]")


def test_a_bucket_of_another_project_is_refused_before_its_objects_are_listed():
    output = terminal(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        answers=["y"],
        code=1,
        OWNER="124",
    )
    assert "does not belong to project demo-project" in output
    assert not re.search(
        "storage (ls|rm)", Path(os.environ["CALLS"]).read_text(), re.MULTILINE
    )


@pytest.mark.parametrize("number", ["", "unknown", "123 456"])
def test_matching_invalid_numbers_cannot_establish_bucket_ownership(number):
    output = terminal(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        answers=["y"],
        code=1,
        OWNER=number,
        PROJECT_NUMBER=number,
    )
    assert "does not belong to project demo-project" in output
    assert "[y/N]" not in output
    assert not re.search("storage (ls|rm)", Path(os.environ["CALLS"]).read_text())


def test_a_failed_preview_a_wrong_confirmation_or_a_pipe_deletes_nothing():
    output = terminal(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        answers=["y"],
        code=1,
        LIST_STATUS="1",
    )
    for answer in ["", "n", "N", "yes", " y", "invalid"]:
        output = terminal(
            "src/delete/gcs.py",
            "prefix",
            "gs://my-bucket/tmp/",
            "--execute",
            answers=[answer],
            code=1,
        )
        assert "Cancelled. Nothing deleted." in output
    result = run(
        "src/delete/gcs.py",
        "prefix",
        "gs://my-bucket/tmp/",
        "--execute",
        code=1,
        stdin="y\n",
    )
    assert "interactive terminal" in result.stdout
    assert "storage rm" not in Path(os.environ["CALLS"]).read_text()
