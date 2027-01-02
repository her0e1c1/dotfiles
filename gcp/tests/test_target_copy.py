import os
import re
from pathlib import Path

import pytest

ORIGINAL = b"""GOOGLE_CLOUD_PROJECT=shared-project
LOCATION=us-central1
CLUSTER_NAME=worker
UNUSED="$(touch executed)"
MYSQL_PWD=demo-secret"""


@pytest.fixture(autouse=True)
def prepare(monkeypatch, home, fake_cloud, picker, typed):
    monkeypatch.setenv("GCP_TARGET", "dev")
    target("batch").write_bytes(ORIGINAL)
    target("dev").write_text("GOOGLE_CLOUD_PROJECT=dev-project\n")


def target(name):
    return Path.home() / ".config/gcp" / f"{name}.env"


def test_target_copy_privately_duplicates_the_named_file_without_interpreting_or_printing_it(
    gcp, capsys, fake_cloud, picker, request
):
    old_mask = os.umask(0o022)
    request.addfinalizer(lambda: os.umask(old_mask))
    target("batch").chmod(0o644)
    assert gcp("target", "copy", "batch", "batch-2") == 0
    assert target("batch-2").read_bytes() == ORIGINAL
    assert target("batch-2").stat().st_mode & 0o777 == 0o600
    out, err = capsys.readouterr()
    assert "gcp use batch-2" in out
    assert "demo-secret" not in out + err
    assert not picker
    assert not fake_cloud.calls
    target("batch-2").write_text("changed\n")
    assert target("batch").read_bytes() == ORIGINAL


def test_target_copy_picks_a_source_and_prompts_for_the_new_name(gcp, typed, picker):
    typed("new\n")
    picker.choice = "batch"
    assert gcp("target", "copy") == 0
    ((listed, options),) = picker
    assert re.search(
        "^  batch +shared-project +us-central1 +worker$", listed, re.MULTILINE
    )
    assert "demo-secret" not in listed
    assert "--accept-nth=2" in options
    assert target("new").read_bytes() == ORIGINAL


def test_target_copy_with_a_source_prompts_only_for_the_new_name(gcp, typed, picker):
    typed("dev_2\n")
    assert gcp("target", "copy", "dev") == 0
    assert not picker
    assert target("dev").read_bytes() == target("dev_2").read_bytes()


def test_target_copy_refuses_existing_names_including_the_source_and_dangling_symlinks(
    gcp, capsys, tmp_path
):
    target("link").symlink_to(tmp_path / "outside")
    for name in ["batch", "dev", "link"]:
        assert gcp("target", "copy", "batch", name) == 1
        assert "already exists" in capsys.readouterr().err
    assert target("batch").read_bytes() == ORIGINAL
    assert "GOOGLE_CLOUD_PROJECT=dev-project" in target("dev").read_text().splitlines()
    assert not (tmp_path / "outside").exists()


def test_target_copy_rejects_missing_sources_and_unsafe_names_without_writing(
    gcp, capsys, typed
):
    assert gcp("target", "copy", "missing", "new") == 1
    assert "No target named 'missing'" in capsys.readouterr().err
    assert gcp("target", "copy", "../gcp/batch", "new") == 2
    assert gcp("target", "copy", "batch", "../escaped") == 2
    typed("bad name\n")
    assert gcp("target", "copy", "batch") == 2
    typed("\n")
    assert gcp("target", "copy", "batch") == 2
    assert not target("new").exists()
    assert not (Path.home() / ".config/escaped.env").exists()


def test_target_copy_writes_nothing_on_picker_cancellation_or_eof_at_the_name_prompt(
    gcp, typed
):
    typed("new\n")
    assert gcp("target", "copy") == 130
    typed("")
    assert gcp("target", "copy", "batch") == 1
    assert sorted(path.name for path in target("batch").parent.iterdir()) == [
        "batch.env",
        "dev.env",
    ]


def test_target_copy_does_not_carry_over_the_authorized_ip_of_the_source(gcp):
    source = target("batch")
    source.write_bytes(ORIGINAL + b"\nAUTHORIZED_CIDR=192.0.2.1/32\n")
    assert gcp("target", "copy", "batch", "batch-2") == 0
    assert b"AUTHORIZED_CIDR" not in target("batch-2").read_bytes()
    assert b"AUTHORIZED_CIDR" in source.read_bytes()
