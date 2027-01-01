from pathlib import Path

import pytest

from gcp_cli.commands import target as command


@pytest.fixture
def opened(monkeypatch):
    calls = []

    def execute(*args, env=None):
        calls.append(args)
        raise SystemExit(0)

    monkeypatch.setattr(command, "execute", execute)
    return calls


@pytest.fixture(autouse=True)
def prepare(monkeypatch, home, fake_cloud, opened):
    (home / ".config/gcp/foo-dev.env").touch()
    (home / ".config/gcp/foo-prod.env").touch()
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    monkeypatch.delenv("VISUAL", raising=False)
    monkeypatch.delenv("EDITOR", raising=False)


def target(name):
    return str(Path.home() / ".config/gcp" / f"{name}.env")


def test_target_edit_opens_the_file_of_the_selected_target(gcp, opened):
    assert gcp("target", "edit") == 0
    assert opened == [("vi", target("foo-dev"))]


def test_target_edit_opens_the_named_target_instead_of_the_selected_one(gcp, opened):
    assert gcp("target", "edit", "foo-prod") == 0
    assert opened == [("vi", target("foo-prod"))]


def test_target_edit_opens_vi_whatever_visual_and_editor_say(gcp, opened, monkeypatch):
    monkeypatch.setenv("VISUAL", "false")
    monkeypatch.setenv("EDITOR", "false")
    assert gcp("target", "edit") == 0
    assert opened == [("vi", target("foo-dev"))]


def test_target_edit_stops_without_a_name_or_a_selected_target(
    gcp, capsys, opened, monkeypatch
):
    monkeypatch.delenv("GCP_TARGET")
    assert gcp("target", "edit") == 2
    assert "No target is selected" in capsys.readouterr().err
    assert not opened


def test_target_edit_stops_when_the_target_has_no_file_and_says_how_to_create_it(
    gcp, capsys, opened
):
    assert gcp("target", "edit", "foo-qa") == 1
    assert "gcp target add foo-qa" in capsys.readouterr().err
    assert not opened
    assert not Path(target("foo-qa")).exists()


def test_target_edit_rejects_an_unsafe_name(gcp, capsys, opened):
    assert gcp("target", "edit", "../escaped") == 2
    assert "A target needs a name like dev" in capsys.readouterr().err
    assert not opened
