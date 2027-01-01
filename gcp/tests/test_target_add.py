import io
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

from gcp_cli import cli
from gcp_cli.commands import target as command

from .support import ROOT

LISTING = (
    "gcloud",
    "projects",
    "list",
    "--sort-by=projectId",
    "--format=value(projectId,name)",
)
PROJECTS = "alpha-project\tAlpha Team\nbeta-project\tBeta Team\n"
PICKER = ("--header-lines=1", "--accept-nth=1", "--prompt", "GCP project > ")


class Picker(list):
    choice: str | None = None

    def __call__(self, rows, *options, env=None):
        self.append((rows, options))
        if self.choice is None:
            raise subprocess.CalledProcessError(130, ["fzf"])
        return self.choice


@pytest.fixture
def root(tmp_path, monkeypatch):
    directory = tmp_path / "root"
    directory.mkdir()
    shutil.copy2(ROOT / ".env.example", directory)
    monkeypatch.setattr(cli, "ROOT", directory)
    return directory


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
def prepare(monkeypatch, home, root, fake_cloud, picker, typed):
    shutil.rmtree(home / ".config")
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    fake_cloud.reply(*LISTING, stdout=PROJECTS)


def target(name):
    return Path.home() / ".config/gcp" / f"{name}.env"


def lines(name):
    return target(name).read_text().splitlines()


def test_target_add_creates_the_file_of_the_named_target_with_private_permissions(
    gcp, capsys, root, request
):
    old_mask = os.umask(0o022)
    request.addfinalizer(lambda: os.umask(old_mask))
    assert gcp("target", "add", "foo-dev", "--project", "demo-project") == 0
    assert (
        f"Created {target('foo-dev')} for the project demo-project."
        in capsys.readouterr().out.splitlines()
    )
    assert target("foo-dev").stat().st_mode & 0o777 == 0o600
    assert not (root / ".env").exists()


def test_target_add_accepts_an_inline_project_before_the_name_and_rejects_missing_or_extra_arguments(
    gcp, fake_cloud, picker
):
    assert gcp("target", "add", "foo-dev", "--project") == 2
    assert gcp("target", "add", "foo-dev", "--project=demo-project", "extra") == 2
    assert gcp("target", "add", "foo-dev", "--all") == 2
    assert gcp("target", "add", "foo-dev", "--unset") == 2
    assert not target("foo-dev").exists()
    assert gcp("target", "add", "--project=demo-project", "foo-dev") == 0
    assert "GOOGLE_CLOUD_PROJECT=demo-project" in lines("foo-dev")
    assert not fake_cloud.calls
    assert not picker


def test_target_add_gives_one_project_to_several_targets_whose_names_can_be_short(
    gcp,
):
    for name in ["dev", "dev-batch", "1", "a_b"]:
        assert gcp("target", "add", name, "--project", "demo-project") == 0
        assert "GOOGLE_CLOUD_PROJECT=demo-project" in lines(name)


def test_target_add_keeps_an_existing_file_and_never_prints_a_value(gcp, capsys):
    target("foo-dev").parent.mkdir(parents=True)
    target("foo-dev").write_text("MYSQL_PWD=demo-secret\n")
    assert gcp("target", "add", "foo-dev", "--project", "demo-project") == 1
    out, err = capsys.readouterr()
    assert (
        f"{target('foo-dev')} already exists. Edit it with: gcp target edit foo-dev"
        in err
    )
    assert "demo-secret" not in out + err
    assert "MYSQL_PWD=demo-secret" in lines("foo-dev")


def test_target_add_ignores_the_target_in_use(gcp, capsys):
    assert gcp("target", "add", "foo-prod", "--project", "demo-project") == 0
    assert "gcp use foo-prod" in capsys.readouterr().out.splitlines()[-1]
    assert target("foo-prod").is_file()
    assert not target("foo-dev").exists()


def test_target_add_sets_the_project_and_keeps_every_other_line_of_env_example(
    gcp, root
):
    assert gcp("target", "add", "foo-dev", "--project", "demo-project") == 0
    assert (
        target("foo-dev")
        .read_text()
        .replace(
            "GOOGLE_CLOUD_PROJECT=demo-project",
            "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id",
        )
        == (root / ".env.example").read_text()
    )


@pytest.mark.parametrize(
    "invalid",
    [
        "",
        ".",
        "..",
        "../escaped",
        "foo/bar",
        "foo dev",
        "Foo-dev",
        "-dev",
        "_dev",
        "dev\nprod",
    ],
)
def test_target_add_rejects_an_unsafe_name_before_writing(gcp, capsys, root, invalid):
    assert gcp("target", "add", "--project", "demo-project", "--", invalid) == 2
    out, err = capsys.readouterr()
    assert not out
    assert "A target needs a name like dev" in err
    assert not (Path.home() / ".config").exists()
    assert not (root / ".env").exists()


@pytest.mark.parametrize("project", ["a-2345", "a23456789012345678901234567890"])
def test_target_add_accepts_project_ids_of_6_and_30_characters(gcp, project):
    assert gcp("target", "add", "foo-dev", "--project", project) == 0
    assert f"GOOGLE_CLOUD_PROJECT={project}" in lines("foo-dev")


@pytest.mark.parametrize(
    "invalid",
    [
        "",
        "a2345",
        "a234567890123456789012345678901",
        "1project",
        "my-project-",
        "My-project",
        "my_project",
        "my project",
        "my-project\nMYSQL_PWD=leak",
        "my-project;id",
        "$(id)-project",
        "example.com:my-project",
    ],
)
def test_target_add_rejects_an_invalid_project_id_before_writing(gcp, capsys, invalid):
    assert gcp("target", "add", "foo-dev", "--project", invalid) == 2
    out, err = capsys.readouterr()
    assert not out
    assert "A project ID has 6 to 30 lowercase letters" in err
    assert not (Path.home() / ".config").exists()


def test_target_add_project_prompts_for_a_name_and_defaults_to_the_project_id(
    gcp, capsys, typed, fake_cloud, picker
):
    typed("\n")
    assert gcp("target", "add", "--project", "demo-project") == 0
    assert "GOOGLE_CLOUD_PROJECT=demo-project" in lines("demo-project")
    assert "gcp use demo-project" in capsys.readouterr().out.splitlines()[-1]
    typed("batch\n")
    assert gcp("target", "add", "--project", "demo-project") == 0
    assert "GOOGLE_CLOUD_PROJECT=demo-project" in lines("batch")
    assert not fake_cloud.calls
    assert not picker


def test_target_add_name_offers_the_projects_with_their_targets_and_asks_for_no_name(
    gcp, capsys, monkeypatch, fake_cloud, picker
):
    target("dev").parent.mkdir(parents=True)
    target("dev").write_text(r"""GOOGLE_CLOUD_PROJECT=beta-project
GOOGLE_CLOUD_PROJECT=alpha-project
MYSQL_PWD=demo-secret
UNUSED="$(touch executed)"
""")
    target("dev-batch").write_text("GOOGLE_CLOUD_PROJECT=alpha-project\n")
    target("hidden").write_text("GOOGLE_CLOUD_PROJECT=hidden-project\n")
    monkeypatch.setenv("GCP_TARGET", "missing")
    picker.choice = "beta-project"
    assert gcp("target", "add", "foo-prod") == 0
    assert picker == [
        (
            r"""PROJECT_ID     NAME        TARGETS
alpha-project  Alpha Team  dev, dev-batch
beta-project   Beta Team   -
""",
            PICKER,
        )
    ]
    assert "GOOGLE_CLOUD_PROJECT=beta-project" in lines("foo-prod")
    out, err = capsys.readouterr()
    assert "gcp use foo-prod" in out.splitlines()[-1]
    assert fake_cloud.calls == [LISTING]
    assert "No target is selected" not in err
    assert "demo-secret" not in out + err


def test_target_add_picks_the_project_then_defaults_the_name_to_its_id(
    gcp, capsys, typed, picker
):
    typed("\n")
    picker.choice = "beta-project"
    assert gcp("target", "add") == 0
    assert "GOOGLE_CLOUD_PROJECT=beta-project" in lines("beta-project")
    assert "gcp use beta-project" in capsys.readouterr().out.splitlines()[-1]
    assert not target("alpha-project").exists()


def test_target_add_never_overwrites_a_name_given_at_the_prompt(
    gcp, capsys, typed, picker
):
    target("dev").parent.mkdir(parents=True)
    target("dev").write_text("GOOGLE_CLOUD_PROJECT=alpha-project\n")
    typed("dev\n")
    picker.choice = "beta-project"
    assert gcp("target", "add") == 1
    assert "already exists" in capsys.readouterr().err
    assert target("dev").read_text() == "GOOGLE_CLOUD_PROJECT=alpha-project\n"


def test_target_add_stops_before_the_project_listing_when_the_name_is_taken_or_invalid(
    gcp, capsys, fake_cloud, picker
):
    target("foo-dev").parent.mkdir(parents=True)
    target("foo-dev").touch()
    picker.choice = "alpha-project"
    assert gcp("target", "add", "foo-dev") == 1
    assert "already exists" in capsys.readouterr().err
    for invalid in ["", "../escape"]:
        assert gcp("target", "add", invalid) == 2
        assert "A target needs a name" in capsys.readouterr().err
    assert not fake_cloud.calls
    assert not picker


def test_target_add_writes_nothing_on_cancellation_eof_or_an_invalid_name(
    gcp, capsys, typed, picker
):
    typed("\n")
    assert gcp("target", "add") == 130
    picker.choice = "alpha-project"
    typed("")
    assert gcp("target", "add") == 1
    typed("../escape\n")
    assert gcp("target", "add") == 2
    assert "A target needs a name" in capsys.readouterr().err
    assert not (Path.home() / ".config").exists()


def test_target_add_treats_an_empty_project_as_an_invalid_id_and_not_as_a_request_for_the_picker(
    gcp, capsys, typed, fake_cloud, picker
):
    typed("dev\n")
    picker.choice = "alpha-project"
    assert gcp("target", "add", "--project", "") == 2
    assert "A project ID has 6 to 30 lowercase letters" in capsys.readouterr().err
    assert not fake_cloud.calls
    assert not picker
    assert not (Path.home() / ".config").exists()


def test_target_add_fails_without_a_picker_when_the_account_has_no_projects(
    gcp, capsys, fake_cloud, picker
):
    fake_cloud.reply(*LISTING)
    assert gcp("target", "add", "foo-dev") == 1
    assert "No projects found" in capsys.readouterr().err
    assert not picker
    assert not (Path.home() / ".config").exists()


def test_a_failed_project_listing_never_offers_partial_results_or_creates_a_target(
    gcp, capsys, typed, fake_cloud, picker
):
    fake_cloud.reply(
        *LISTING, stdout=PROJECTS, code=3, stderr="Project listing failed\n"
    )
    typed("dev\n")
    picker.choice = "alpha-project"
    assert gcp("target", "add") == 3
    assert "Project listing failed" in capsys.readouterr().err
    assert not picker
    assert not (Path.home() / ".config").exists()
