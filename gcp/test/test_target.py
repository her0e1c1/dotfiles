import stat
import subprocess
from pathlib import Path

import pytest
import typer

from gcp_cli.config import directory, target_file, target_path, values
from gcp_cli.runner import ROOT
from gcp_cli.target import complete_name

PROJECTS = "alpha-project\tAlpha Team\nbeta-project\tBeta Team\n"


@pytest.fixture
def known_targets(target_env):
    target_env.write_text(
        'GOOGLE_CLOUD_PROJECT=old-project\nexport GOOGLE_CLOUD_PROJECT="alpha-project" # active\n'
        "MYSQL_PWD=demo-secret\ntouch executed\n"
    )
    target_path("dev-batch").write_text(
        "GOOGLE_CLOUD_PROJECT='alpha-project'\nCLUSTER_NAME=worker\n"
    )
    target_path("empty").write_text("# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n")


def test_target_file_uses_the_selected_target_and_never_expands_values(target_env):
    target_env.write_text(
        'export FOO="hello world"\r\nBAR=${FOO}\r\nNAME=old\r\nNAME=new # selected\r\n'
    )
    assert target_file() == target_env
    assert values(target_file("dev")) == {"FOO": "hello world", "BAR": "${FOO}", "NAME": "new"}


@pytest.mark.parametrize("name", [None, "../escape", "missing"])
def test_target_file_requires_an_existing_valid_target(name, capsys):
    with pytest.raises(typer.Exit) as exc:
        target_file(name)
    assert exc.value.exit_code == 2
    assert capsys.readouterr().err


def test_add_creates_private_targets_from_the_template_and_ignores_selection(
    cli, monkeypatch, commands
):
    monkeypatch.setenv("GCP_TARGET", "other")
    template = (ROOT / ".env.example").read_text()
    for name in ("dev", "dev-batch", "1", "a_b"):
        result = cli("target", "add", name, "--project", "demo-project")
        path = target_path(name)
        assert f"Created {path} for the project demo-project." in result.stdout
        assert f"gcp use {name}" in result.stdout
        assert stat.S_IMODE(path.stat().st_mode) == 0o600
        assert values(path) == {"GOOGLE_CLOUD_PROJECT": "demo-project"}
        assert path.read_text() == template.replace(
            "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id", "GOOGLE_CLOUD_PROJECT=demo-project"
        )
    assert not target_path("other").exists()
    assert not Path(".env").exists()
    commands.assert_not_called()


@pytest.mark.parametrize(
    "name",
    ["", ".", "..", "../escaped", "foo/bar", "foo dev", "Foo-dev", "-dev", "_dev", "dev\nprod"],
)
def test_invalid_name_stops_before_project_listing_or_writing(cli, commands, name):
    result = cli("target", "add", "--", name, code=2)
    assert "A target needs a name like dev" in result.stderr
    assert result.stdout == ""
    assert not directory().exists()
    commands.assert_not_called()


@pytest.mark.parametrize("project", ["a-2345", "a23456789012345678901234567890"])
def test_project_id_boundaries(cli, project):
    cli("target", "add", "dev", "--project", project)
    assert values(target_file("dev"))["GOOGLE_CLOUD_PROJECT"] == project


@pytest.mark.parametrize(
    "project",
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
def test_invalid_project_stops_before_picker_or_writing(cli, commands, project):
    result = cli("target", "add", "dev", "--project", project, code=2)
    assert "A project ID has 6 to 30 lowercase letters" in result.stderr
    assert result.stdout == ""
    assert not directory().exists()
    commands.assert_not_called()


def test_add_never_overwrites_or_prints_existing_values(cli, target_env, commands):
    original = "MYSQL_PWD=demo-secret\n"
    target_env.write_text(original)
    for args in (("dev",), ("dev", "--project", "demo-project"), ("--project", "demo-project")):
        result = cli("target", "add", *args, input="dev\n", code=1)
        assert f"{target_env} already exists. Edit it with: gcp target edit dev" in result.stderr
        assert "demo-secret" not in result.output
        assert target_env.read_text() == original
    commands.assert_not_called()


@pytest.mark.parametrize(("answer", "name"), [("\n", "demo-project"), ("batch\n", "batch")])
def test_add_with_project_prompts_for_name_without_listing_projects(cli, commands, answer, name):
    result = cli("target", "add", "--project", "demo-project", input=answer)
    assert f"gcp use {name}" in result.stdout
    assert values(target_file(name)) == {"GOOGLE_CLOUD_PROJECT": "demo-project"}
    commands.assert_not_called()


@pytest.mark.parametrize("given", [(), ("foo-prod",)])
def test_add_offers_projects_with_all_matching_targets(cli, known_targets, commands, given):
    target_path("hidden").write_text("GOOGLE_CLOUD_PROJECT=hidden-project\n")
    commands.side_effect = [
        subprocess.CompletedProcess([], 0, PROJECTS),
        subprocess.CompletedProcess([], 0, "beta-project\n"),
    ]
    result = cli(
        "target", "add", *given, input="" if given else "\n", env={"GCP_TARGET": "missing"}
    )
    listing, picker = commands.call_args_list
    assert listing.args[0][:4] == (ROOT / "run.sh", "gcloud", "projects", "list")
    assert listing.kwargs["stdin"] == subprocess.DEVNULL
    assert picker.args[0][0] == "fzf"
    assert "--accept-nth=1" in picker.args[0]
    assert picker.kwargs["input"] == (
        "PROJECT_ID     NAME        TARGETS\n"
        "alpha-project  Alpha Team  dev, dev-batch\n"
        "beta-project   Beta Team   -\n"
    )
    name = given[0] if given else "beta-project"
    assert values(target_file(name)) == {"GOOGLE_CLOUD_PROJECT": "beta-project"}
    assert f"gcp use {name}" in result.stdout
    assert "demo-secret" not in result.output
    assert not Path("executed").exists()


@pytest.mark.parametrize(
    ("choice", "answer", "code"), [(130, "\n", 130), (0, "", 1), (0, "../unsafe\n", 2)]
)
def test_add_cancellation_eof_and_bad_name_leave_nothing(cli, commands, choice, answer, code):
    commands.side_effect = [
        subprocess.CompletedProcess([], 0, PROJECTS),
        subprocess.CompletedProcess([], choice, "alpha-project\n"),
    ]
    cli("target", "add", input=answer, code=code)
    assert not directory().exists()


def test_add_with_no_projects_stops_without_picker(cli, commands):
    result = cli("target", "add", "foo", code=1)
    assert "No projects found" in result.stderr
    commands.assert_called_once()
    assert not directory().exists()


@pytest.mark.parametrize("args", [("add",), ("list", "--all")])
def test_failed_project_listing_discards_partial_results(cli, commands, args):
    commands.return_value = subprocess.CompletedProcess([], 3, PROJECTS)
    result = cli("target", *args, code=3)
    assert not result.stdout
    commands.assert_called_once()
    assert not directory().exists()


def test_list_and_default_command_mark_only_selected_target_and_keep_values_private(
    cli, known_targets, commands
):
    expected = (
        "  NAME       PROJECT\n"
        "* dev        alpha-project\n"
        "  dev-batch  alpha-project\n"
        "  empty      -\n"
    )
    assert cli("target").output == expected
    for target in ("", "missing"):
        assert cli("target", "list", env={"GCP_TARGET": target}).output == expected.replace(
            "*", " "
        )
    assert not Path("executed").exists()
    commands.assert_not_called()


def test_list_and_use_with_no_targets_explain_how_to_add_one(cli, commands):
    for result in (cli("target", "list"), cli("use", code=1)):
        assert not result.stdout
        assert "gcp target add" in result.stderr
    commands.assert_not_called()


def test_list_all_includes_projects_without_targets_and_targets_without_access(
    cli, known_targets, commands
):
    target_path("hidden").write_text("GOOGLE_CLOUD_PROJECT=hidden-project\n")
    commands.return_value.stdout = PROJECTS
    assert cli("target", "list", "--all").output == (
        "  NAME       PROJECT         PROJECT_NAME\n"
        "* dev        alpha-project   Alpha Team\n"
        "  dev-batch  alpha-project   Alpha Team\n"
        "  empty      -               -\n"
        "  hidden     hidden-project  -\n"
        "  -          beta-project    Beta Team\n"
    )
    commands.assert_called_once()
    commands.return_value.stdout = ""
    assert "* dev        alpha-project   -" in cli("target", "list", "--all").output


def test_list_all_works_without_a_target(cli, commands):
    commands.return_value.stdout = PROJECTS
    result = cli("target", "list", "--all", env={"GCP_TARGET": "missing"})
    assert result.output == (
        "  NAME  PROJECT        PROJECT_NAME\n"
        "  -     alpha-project  Alpha Team\n"
        "  -     beta-project   Beta Team\n"
    )


def test_use_prints_only_the_name_and_rejects_project_conflicts(cli, known_targets, commands):
    assert cli("use", "dev").output == "dev\n"
    assert cli("use", "--unset").output == ""
    assert "not both" in cli("use", "--unset", "dev", code=2).stderr
    assert "Targets: dev dev-batch empty" in cli("use", "unknown", code=1).stderr
    for name, project in (("dev", "alpha-project"), ("empty", "<unset>")):
        result = cli("use", name, code=2, env={"CLOUDSDK_CORE_PROJECT": "beta-project"})
        assert not result.stdout
        assert f"GOOGLE_CLOUD_PROJECT={project}" in result.stderr
        assert "unset CLOUDSDK_CORE_PROJECT" in result.stderr
    commands.assert_not_called()


def test_edit_opens_selected_or_named_file_in_vi(cli, known_targets, commands):
    cli("target", "edit", env={"VISUAL": "false", "EDITOR": "false"})
    assert commands.call_args.args[0] == ("vi", target_file())
    cli("target", "edit", "dev-batch")
    assert commands.call_args.args[0] == ("vi", target_file("dev-batch"))


@pytest.mark.parametrize(
    ("args", "code", "message"),
    [
        ((), 2, "No target is selected"),
        (("missing",), 1, "gcp target add missing"),
        (("../escaped",), 2, "A target needs a name like dev"),
    ],
)
def test_edit_validates_before_opening(cli, commands, args, code, message):
    assert message in cli("target", "edit", *args, code=code).stderr
    commands.assert_not_called()
    assert not directory().exists()


def test_rm_previews_and_removes_only_the_named_file(cli, known_targets, commands):
    result = cli("target", "rm", "dev-batch", input="y\n", env={"CLOUDSDK_CORE_PROJECT": "other"})
    for message in (
        "Target   dev-batch",
        "Project  alpha-project",
        "File     ~/.config/gcp/dev-batch.env",
        "GCP_TARGET=dev-batch gcp sql-down",
        "kubeconfig",
        "Remove this local target? [y/N]",
    ):
        assert message in result.stderr
    assert not target_path("dev-batch").exists()
    assert target_file("dev").exists()
    assert "demo-secret" not in result.output
    commands.assert_not_called()


def test_use_and_rm_share_the_picker_and_complete_only_valid_names(cli, known_targets, commands):
    (directory() / "dev copy.env").touch()
    assert complete_name("dev") == ["dev", "dev-batch"]
    commands.return_value.stdout = "dev-batch\n"
    assert cli("use").output == "dev-batch\n"
    cli("target", "rm", input="Y\n")
    first, second = commands.call_args_list
    assert first == second
    assert first.kwargs["input"] == (
        "  NAME       PROJECT        CLUSTER\n"
        "* dev        alpha-project  -\n"
        "  dev-batch  alpha-project  worker\n"
        "  empty      -              -\n"
    )
    assert "--accept-nth=2" in first.args[0]
    assert not target_path("dev-batch").exists()


@pytest.mark.parametrize("args", [(), ("dev",)])
def test_rm_refuses_the_selected_target_before_confirmation(cli, known_targets, commands, args):
    commands.return_value.stdout = "dev\n"
    result = cli("target", "rm", *args, input="y\n", code=2)
    assert "gcp use --unset" in result.stderr
    assert "[y/N]" not in result.stderr
    assert target_file("dev").exists()


def test_rm_rejects_missing_unsafe_and_extra_arguments_before_confirming(cli, known_targets):
    for args, code in [
        (("missing",), 1),
        (("../escape",), 2),
        (("empty", "dev"), 2),
        (("empty", "--force"), 2),
    ]:
        result = cli("target", "rm", *args, code=code, input="y\n")
        assert "[y/N]" not in result.stderr
    assert target_file("empty").exists()


def test_rm_cancels_on_escape_eof_and_anything_except_a_single_y(cli, known_targets, commands):
    commands.return_value.returncode = 130
    assert "[y/N]" not in cli("target", "rm", code=130).stderr
    for answer in ("", "y", "Y", "\n", "n\n", "N\n", "yes\n", " y\n", "invalid\n"):
        assert "Cancelled" in cli("target", "rm", "empty", input=answer, code=1).stderr
    assert target_file("empty").exists()


def test_rm_incomplete_target_without_selection_and_help(cli, known_targets, commands):
    help_text = cli("target", "rm", "--help").output
    assert "~/.config/gcp/<name>.env" in help_text
    assert "fzf" in help_text
    result = cli("target", "rm", "empty", input="y\n", env={"GCP_TARGET": ""})
    assert "Project  -" in result.stderr
    assert not target_path("empty").exists()
    commands.assert_not_called()
