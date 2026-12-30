import os
import re
import shutil
from pathlib import Path

import pytest

from ..support import run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    Path("original").write_text(r"""export GOOGLE_CLOUD_PROJECT="shared-project"
LOCATION=us-central1
CLUSTER_NAME=worker
touch executed
""")
    with Path("original").open("a") as stream:
        stream.write("MYSQL_PWD=demo-secret")
    shutil.copy2("original", f"{Path.home() / '.config/gcp'}/batch.env")
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=dev-project\n"
    )
    stub(
        Path("bin/fzf"),
        r"""#!/bin/bash
cat >listed
[[ -n ${CHOICE:-} ]] || exit 130
echo "$CHOICE"
""",
    )


def test_target_copy_privately_duplicates_the_named_file_without_interpreting_or_printing_it(
    request,
):
    old_mask = os.umask(0o022)
    request.addfinalizer(lambda: os.umask(old_mask))
    (Path.home() / ".config/gcp/batch.env").chmod(0o644)
    result = run("./cli.sh", "target", "copy", "batch", "batch-2", separate=True)
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/batch-2.env").read_bytes()
    )
    assert (Path.home() / ".config/gcp/batch-2.env").stat().st_mode & 0o777 == 0o600
    assert "gcp use batch-2" in result.stdout
    assert "demo-secret" not in f"{result.stdout}{result.stderr}"
    assert not Path("listed").exists()
    assert not Path("executed").exists()
    (Path.home() / ".config/gcp/batch-2.env").write_text("changed\n")
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/batch.env").read_bytes()
    )


def test_target_copy_picks_a_source_and_prompts_for_the_new_name():
    run("./cli.sh", "target", "copy", separate=True, stdin="new\n", CHOICE="batch")
    assert re.search(
        "^  batch +shared-project +us-central1 +worker$",
        Path("listed").read_text(),
        re.MULTILINE,
    )
    assert "demo-secret" not in Path("listed").read_text()
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/new.env").read_bytes()
    )


def test_target_copy_with_a_source_prompts_only_for_the_new_name():
    run("./cli.sh", "target", "copy", "dev", stdin="dev_2\n")
    assert not Path("listed").exists()
    assert (Path.home() / ".config/gcp/dev.env").read_bytes() == (
        Path.home() / ".config/gcp/dev_2.env"
    ).read_bytes()


def test_target_copy_refuses_existing_names_including_the_source_and_dangling_symlinks():
    (Path.home() / ".config/gcp/link.env").symlink_to(f"{Path.cwd()}/outside")
    for name in ["batch", "dev", "link"]:
        result = run("./cli.sh", "target", "copy", "batch", name, code=1, separate=True)
        assert "already exists" in result.stderr
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/batch.env").read_bytes()
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=dev-project"
        in (Path.home() / ".config/gcp/dev.env").read_text().splitlines()
    )
    assert not Path("outside").exists()


def test_target_copy_rejects_missing_sources_and_unsafe_names_without_writing():
    result = run("./cli.sh", "target", "copy", "missing", "new", code=1)
    assert "No target named 'missing'" in result.stdout
    run("./cli.sh", "target", "copy", "../gcp/batch", "new", code=2)
    run("./cli.sh", "target", "copy", "batch", "../escaped", code=2)
    run("./cli.sh", "target", "copy", "batch", code=2, stdin="bad name\n")
    run("./cli.sh", "target", "copy", "batch", code=2, stdin="\n")
    assert not (Path.home() / ".config/gcp/new.env").exists()
    assert not (Path.home() / ".config/gcp/../escaped.env").exists()


def test_target_copy_writes_nothing_on_picker_cancellation_or_eof_at_the_name_prompt():
    run("./cli.sh", "target", "copy", code=130, stdin="new\n")
    run("./cli.sh", "target", "copy", "batch", code=1)
    assert sorted(p.name for p in (Path.home() / ".config/gcp").iterdir()) == [
        "batch.env",
        "dev.env",
    ]
