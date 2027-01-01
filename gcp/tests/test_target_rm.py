import io
import re
import subprocess
import sys
from pathlib import Path

import pytest

from gcp_cli.commands import target as command

from .support import assert_ordered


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
    monkeypatch.setattr(command, "fzf", fake)
    return fake


@pytest.fixture
def typed(monkeypatch):
    def type_(text):
        monkeypatch.setattr(sys, "stdin", io.StringIO(text))

    type_("")
    return type_


@pytest.fixture(autouse=True)
def prepare(monkeypatch, home, fake_cloud, picker, typed):
    monkeypatch.setenv("GCP_TARGET", "dev")
    target("dev").write_text("GOOGLE_CLOUD_PROJECT=shared-project\n")
    target("batch").write_text(r"""GOOGLE_CLOUD_PROJECT=shared-project
LOCATION=us-central1
CLUSTER_NAME=worker
MYSQL_PWD=demo-secret
UNUSED="$(touch executed)"
""")


def target(name):
    return Path.home() / ".config/gcp" / f"{name}.env"


def test_target_rm_previews_the_named_local_file_and_removes_only_that_target_on_y(
    gcp, capsys, typed, fake_cloud, picker, monkeypatch
):
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "other-project")
    typed("y\n")
    assert gcp("target", "rm", "batch") == 0
    out, err = capsys.readouterr()
    assert "Target   batch" in err
    assert "Project  shared-project" in err
    assert "File     ~/.config/gcp/batch.env" in err
    assert "GCP_TARGET=batch gcp sql down" in err
    assert "kubeconfig" in err
    assert "Remove this local target? [y/N]" in err
    assert "demo-secret" not in out + err
    assert not picker
    assert not fake_cloud.calls
    assert not target("batch").exists()
    assert (
        "GOOGLE_CLOUD_PROJECT=shared-project" in target("dev").read_text().splitlines()
    )


def test_target_rm_without_a_name_offers_the_use_picker_and_confirms_the_chosen_target(
    gcp, typed, picker
):
    typed("Y\n")
    picker.choice = "batch"
    assert gcp("target", "rm") == 0
    ((listed, options),) = picker
    assert re.search(
        "^  batch +shared-project +us-central1 +worker$", listed, re.MULTILINE
    )
    assert re.search("^\\* dev +shared-project +- +-$", listed, re.MULTILINE)
    assert "demo-secret" not in listed
    assert options == (
        "--header-lines=1",
        "--select-1",
        "--delimiter= +",
        "--accept-nth=2",
        "--prompt",
        "GCP target > ",
    )
    assert not target("batch").exists()
    assert target("dev").is_file()


def test_target_rm_refuses_the_selected_target_by_name_or_picker_before_confirmation(
    gcp, capsys, typed, picker
):
    typed("y\n")
    assert gcp("target", "rm", "dev") == 2
    err = capsys.readouterr().err
    assert "gcp use --unset" in err
    assert "[y/N]" not in err
    picker.choice = "dev"
    assert gcp("target", "rm") == 2
    err = capsys.readouterr().err
    assert "gcp use --unset" in err
    assert "[y/N]" not in err
    assert target("dev").is_file()


def test_target_rm_keeps_the_file_on_esc_eof_or_any_answer_except_y_or_y(
    gcp, capsys, typed, picker
):
    typed("y\n")
    assert gcp("target", "rm") == 130
    assert "[y/N]" not in capsys.readouterr().err
    typed("n\n")
    picker.choice = "batch"
    assert gcp("target", "rm") == 1
    assert "Remove this local target? [y/N]" in capsys.readouterr().err
    assert target("batch").is_file()
    typed("")
    assert gcp("target", "rm", "batch") == 1
    for answer in ["", "n", "N", "yes", " y", "invalid"]:
        typed(answer + "\n")
        assert gcp("target", "rm", "batch") == 1
        assert "Cancelled" in capsys.readouterr().err
    assert "MYSQL_PWD=demo-secret" in target("batch").read_text().splitlines()


def test_target_rm_rejects_missing_unsafe_and_multiple_names_before_confirmation(
    gcp, capsys, typed
):
    typed("y\n")
    assert gcp("target", "rm", "missing") == 1
    err = capsys.readouterr().err
    assert "No target named 'missing'" in err
    assert "[y/N]" not in err
    assert gcp("target", "rm", "../gcp/batch") == 2
    assert "A target needs a name" in capsys.readouterr().err
    assert gcp("target", "rm", "batch", "dev") == 2
    assert gcp("target", "rm", "batch", "--force") == 2
    assert target("batch").is_file()
    assert target("dev").is_file()


def test_target_rm_can_remove_an_incomplete_target_with_no_selection(
    gcp, capsys, typed, monkeypatch
):
    target("empty").touch()
    monkeypatch.setenv("GCP_TARGET", "")
    typed("y\n")
    assert gcp("target", "rm", "empty") == 0
    assert "Project  -" in capsys.readouterr().err
    assert not target("empty").exists()


def test_target_rm_help_describes_local_removal_without_launching_the_picker(
    gcp, capsys, picker
):
    assert gcp("target", "rm", "--help") == 0
    assert_ordered(
        capsys.readouterr().out,
        "target rm ",
        "[name]",
        "~/.config/gcp/<name>.env",
        "fzf",
    )
    assert not picker
