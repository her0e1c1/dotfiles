import re
from pathlib import Path

import pytest

from ..support import assert_ordered, run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=shared-project\n"
    )
    (
        Path.home() / ".config/gcp/batch.env"
    ).write_text(r"""export GOOGLE_CLOUD_PROJECT="shared-project"
LOCATION=us-central1
CLUSTER_NAME=worker
MYSQL_PWD=demo-secret
touch executed
""")
    stub(Path("bin/docker"), f'#!/bin/sh\ntouch "{Path.cwd()!s}/launched"\nexit 99\n')
    stub(Path("bin/gcloud"), f'#!/bin/sh\ntouch "{Path.cwd()!s}/launched"\nexit 99\n')
    stub(Path("run.sh"), f'#!/bin/sh\ntouch "{Path.cwd()!s}/launched"\nexit 99\n')
    stub(
        Path("bin/fzf"),
        r"""#!/bin/bash
cat >listed
[[ -n ${CHOICE:-} ]] || exit 130
echo "$CHOICE"
""",
    )


def test_target_rm_previews_the_named_local_file_and_removes_only_that_target_on_y():
    result = run(
        "./cli.sh",
        "target",
        "rm",
        "batch",
        separate=True,
        stdin="y\n",
        CLOUDSDK_CORE_PROJECT="other-project",
    )
    assert "Target   batch" in result.stderr
    assert "Project  shared-project" in result.stderr
    assert "File     ~/.config/gcp/batch.env" in result.stderr
    assert "GCP_TARGET=batch gcp sql down" in result.stderr
    assert "kubeconfig" in result.stderr
    assert "Remove this local target? [y/N]" in result.stderr
    assert "demo-secret" not in f"{result.stdout}{result.stderr}"
    assert not Path("listed").exists()
    assert not Path("launched").exists()
    assert not Path("executed").exists()
    assert not (Path.home() / ".config/gcp/batch.env").exists()
    assert (
        "GOOGLE_CLOUD_PROJECT=shared-project"
        in (Path.home() / ".config/gcp/dev.env").read_text().splitlines()
    )


def test_target_rm_without_a_name_offers_the_use_picker_and_confirms_the_chosen_target():
    run("./cli.sh", "target", "rm", separate=True, stdin="Y\n", CHOICE="batch")
    assert re.search(
        "^  batch +shared-project +us-central1 +worker$",
        Path("listed").read_text(),
        re.MULTILINE,
    )
    assert re.search(
        "^\\* dev +shared-project +- +-$", Path("listed").read_text(), re.MULTILINE
    )
    assert "demo-secret" not in Path("listed").read_text()
    assert not (Path.home() / ".config/gcp/batch.env").exists()
    assert (Path.home() / ".config/gcp/dev.env").is_file()


def test_target_rm_refuses_the_selected_target_by_name_or_picker_before_confirmation():
    result = run("./cli.sh", "target", "rm", "dev", code=2, separate=True, stdin="y\n")
    assert "gcp use --unset" in result.stderr
    assert "[y/N]" not in result.stderr
    result = run(
        "./cli.sh", "target", "rm", code=2, separate=True, stdin="y\n", CHOICE="dev"
    )
    assert "gcp use --unset" in result.stderr
    assert "[y/N]" not in result.stderr
    assert (Path.home() / ".config/gcp/dev.env").is_file()


def test_target_rm_keeps_the_file_on_esc_eof_or_any_answer_except_y_or_y():
    result = run("./cli.sh", "target", "rm", code=130, separate=True, stdin="y\n")
    assert "[y/N]" not in result.stderr
    result = run(
        "./cli.sh", "target", "rm", code=1, separate=True, stdin="n\n", CHOICE="batch"
    )
    assert "Remove this local target? [y/N]" in result.stderr
    assert (Path.home() / ".config/gcp/batch.env").is_file()
    result = run("./cli.sh", "target", "rm", "batch", code=1)
    for answer in ["", "n", "N", "yes", " y", "invalid"]:
        result = run("./cli.sh", "target", "rm", "batch", code=1, stdin=answer + "\n")
        assert "Cancelled" in result.stdout
    assert (
        "MYSQL_PWD=demo-secret"
        in (Path.home() / ".config/gcp/batch.env").read_text().splitlines()
    )


def test_target_rm_rejects_missing_unsafe_and_multiple_names_before_confirmation():
    result = run(
        "./cli.sh", "target", "rm", "missing", code=1, separate=True, stdin="y\n"
    )
    assert "No target named 'missing'" in result.stderr
    assert "[y/N]" not in result.stderr
    result = run("./cli.sh", "target", "rm", "../gcp/batch", code=2, stdin="y\n")
    assert "A target needs a name" in result.stdout
    run("./cli.sh", "target", "rm", "batch", "dev", code=None, stdin="y\n")
    run("./cli.sh", "target", "rm", "batch", "--force", code=None, stdin="y\n")
    assert (Path.home() / ".config/gcp/batch.env").is_file()
    assert (Path.home() / ".config/gcp/dev.env").is_file()


def test_target_rm_can_remove_an_incomplete_target_with_no_selection():
    (Path.home() / ".config/gcp/empty.env").touch()
    result = run(
        "./cli.sh", "target", "rm", "empty", separate=True, stdin="y\n", GCP_TARGET=""
    )
    assert "Project  -" in result.stderr
    assert not (Path.home() / ".config/gcp/empty.env").exists()


def test_target_rm_help_describes_local_removal_without_launching_the_picker():
    result = run("./cli.sh", "target", "rm", "--help")
    assert_ordered(
        result.stdout, "target rm ", "[name]", "~/.config/gcp/<name>.env", "fzf"
    )
    assert not Path("listed").exists()
