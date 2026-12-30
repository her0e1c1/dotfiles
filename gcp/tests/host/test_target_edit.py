from pathlib import Path

import pytest

from ..support import run, stub


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch, cli):
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/foo-dev.env").touch()
    (Path.home() / ".config/gcp/foo-prod.env").touch()
    (tmp_path / "bin").mkdir(parents=True, exist_ok=True)
    stub(
        tmp_path / "bin/vi",
        '#!/bin/sh\nprintf "%s\\n" "$@" >"{}"\n'.format(str(f"{tmp_path}/opened")),
    )
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    monkeypatch.delenv("VISUAL", raising=False)
    monkeypatch.delenv("EDITOR", raising=False)


def test_target_edit_opens_the_file_of_the_selected_target(tmp_path):
    run("./cli.sh", "target", "edit")
    assert (tmp_path / "opened").read_text().rstrip(
        "\n"
    ) == f"{Path.home()}/.config/gcp/foo-dev.env"


def test_target_edit_opens_the_named_target_instead_of_the_selected_one(tmp_path):
    run("./cli.sh", "target", "edit", "foo-prod")
    assert (tmp_path / "opened").read_text().rstrip(
        "\n"
    ) == f"{Path.home()}/.config/gcp/foo-prod.env"


def test_target_edit_opens_vi_whatever_visual_and_editor_say(tmp_path):
    run("./cli.sh", "target", "edit", VISUAL="false", EDITOR="false")
    assert (tmp_path / "opened").read_text().rstrip(
        "\n"
    ) == f"{Path.home()}/.config/gcp/foo-dev.env"


def test_target_edit_stops_without_a_name_or_a_selected_target(tmp_path, monkeypatch):
    monkeypatch.delenv("GCP_TARGET", raising=False)
    result = run("./cli.sh", "target", "edit", code=2, separate=True)
    assert "No target is selected" in result.stderr
    assert not (tmp_path / "opened").exists()


def test_target_edit_stops_when_the_target_has_no_file_and_says_how_to_create_it(
    tmp_path,
):
    result = run("./cli.sh", "target", "edit", "foo-qa", code=1, separate=True)
    assert "gcp target add foo-qa" in result.stderr
    assert not (tmp_path / "opened").exists()
    assert not (Path.home() / ".config/gcp/foo-qa.env").exists()


def test_target_edit_rejects_an_unsafe_name(tmp_path):
    result = run("./cli.sh", "target", "edit", "../escaped", code=2, separate=True)
    assert "A target needs a name like dev" in result.stderr
    assert not (tmp_path / "opened").exists()
