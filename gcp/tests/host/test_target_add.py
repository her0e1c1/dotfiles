import json
import os
import shutil
from pathlib import Path

import pytest

from ..support import ROOT, run, stub


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch, cli):
    for source in [ROOT / "run.sh", *ROOT.glob("compose*.yaml")]:
        shutil.copy2(source, tmp_path)
    Path.home().mkdir(parents=True, exist_ok=True)
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    monkeypatch.delenv("GOOGLE_CLOUD_PROJECT", raising=False)
    monkeypatch.delenv("LOCATION", raising=False)
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    monkeypatch.delenv("CLOUDSDK_ACTIVE_CONFIG_NAME", raising=False)
    monkeypatch.delenv("KUBECONFIG", raising=False)


def stub_picker():
    Path("bin").mkdir(parents=True, exist_ok=True)
    Path("projects").write_text("alpha-project\tAlpha Team\nbeta-project\tBeta Team\n")
    stub(
        Path("bin/docker"),
        r"""#!/bin/bash
echo "$*" >>calls
cat projects
if [[ -n ${GCLOUD_EXIT:-} ]]; then
  echo "Project listing failed" >&2
  exit "$GCLOUD_EXIT"
fi
""",
    )
    stub(
        Path("bin/fzf"),
        r"""#!/bin/bash
[[ " $* " == *' --header-lines=1 '* && " $* " == *' --accept-nth=1 '* ]] || exit 2
cat >table
[[ -n ${CHOICE:-} ]] || exit 130
awk -v id="$CHOICE" 'NR > 1 && $1 == id { print $1 }' table
""",
    )


def test_target_add_creates_the_file_of_the_named_target_with_private_permissions(
    request,
):
    old_mask = os.umask(0o022)
    request.addfinalizer(lambda: os.umask(old_mask))
    result = run(
        "./cli.sh",
        "target",
        "add",
        "foo-dev",
        "--project",
        "demo-project",
        separate=True,
    )
    assert (
        f"Created {Path.home() / '.config/gcp/foo-dev.env'} for the project demo-project."
        in result.stdout.splitlines()
    )
    assert (Path.home() / ".config/gcp/foo-dev.env").stat().st_mode & 0o777 == 0o600
    assert not Path(".env").exists()


def test_target_add_accepts_an_inline_project_before_the_name_and_rejects_missing_or_extra_arguments():
    stub_picker()
    run("./cli.sh", "target", "add", "foo-dev", "--project", code=2)
    run(
        "./cli.sh",
        "target",
        "add",
        "foo-dev",
        "--project=demo-project",
        "extra",
        code=2,
    )
    run("./cli.sh", "target", "add", "foo-dev", "--all", code=2)
    run("./cli.sh", "target", "add", "foo-dev", "--unset", code=2)
    assert not (Path.home() / ".config/gcp/foo-dev.env").exists()
    run("./cli.sh", "target", "add", "--project=demo-project", "foo-dev")
    assert (
        "GOOGLE_CLOUD_PROJECT=demo-project"
        in (Path.home() / ".config/gcp/foo-dev.env").read_text().splitlines()
    )
    assert not Path("calls").exists()


def test_a_new_target_file_has_the_project_and_needs_nothing_else():
    run("./cli.sh", "target", "add", "foo-dev", "--project", "demo-project")
    env = json.loads(
        run(
            "docker",
            "compose",
            "--env-file",
            Path.home() / ".config/gcp/foo-dev.env",
            "-f",
            "compose.yaml",
            "-f",
            "compose.target.yaml",
            "config",
            "--format",
            "json",
        ).stdout
    )["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert all(
        env.get(key) is None
        for key in ["LOCATION", "CLUSTER_NAME", "INSTANCE_NAME", "BILLING_TABLE"]
    )


def test_target_add_gives_one_project_to_several_targets_whose_names_can_be_short():
    for name in ["dev", "dev-batch", "1", "a_b"]:
        run("./cli.sh", "target", "add", name, "--project", "demo-project")
        assert (
            "GOOGLE_CLOUD_PROJECT=demo-project"
            in (Path.home() / ".config/gcp" / f"{name}.env").read_text().splitlines()
        )


def test_target_add_keeps_an_existing_file_and_never_prints_a_value():
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/foo-dev.env").write_text("MYSQL_PWD=demo-secret\n")
    result = run(
        "./cli.sh",
        "target",
        "add",
        "foo-dev",
        "--project",
        "demo-project",
        code=1,
        separate=True,
    )
    assert (
        f"{Path.home() / '.config/gcp/foo-dev.env'} already exists. Edit it with: gcp target edit foo-dev"
        in result.stderr
    )
    assert "demo-secret" not in result.stdout + result.stderr
    assert (
        "MYSQL_PWD=demo-secret"
        in (Path.home() / ".config/gcp/foo-dev.env").read_text().splitlines()
    )


def test_target_add_ignores_the_target_in_use():
    result = run(
        "./cli.sh",
        "target",
        "add",
        "foo-prod",
        "--project",
        "demo-project",
        separate=True,
    )
    assert "gcp use foo-prod" in result.stdout.splitlines()[-1]
    assert (Path.home() / ".config/gcp/foo-prod.env").is_file()
    assert not (Path.home() / ".config/gcp/foo-dev.env").exists()


def test_target_add_sets_the_project_and_keeps_every_other_line_of_env_example():
    run("./cli.sh", "target", "add", "foo-dev", "--project", "demo-project")
    assert (Path.home() / ".config/gcp/foo-dev.env").read_text().replace(
        "GOOGLE_CLOUD_PROJECT=demo-project",
        "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id",
    ) == Path(".env.example").read_text()


def test_target_add_rejects_an_unsafe_name_before_writing():
    for invalid in [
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
    ]:
        result = run(
            "./cli.sh",
            "target",
            "add",
            "--project",
            "demo-project",
            "--",
            invalid,
            code=None,
            separate=True,
        )
        assert not result.stdout
        assert "A target needs a name like dev" in result.stderr
        assert not (Path.home() / ".config").exists()
    assert not Path(".env").exists()


def test_target_add_accepts_project_ids_of_6_and_30_characters():
    run("./cli.sh", "target", "add", "foo-dev", "--project", "a-2345")
    assert (
        "GOOGLE_CLOUD_PROJECT=a-2345"
        in (Path.home() / ".config/gcp/foo-dev.env").read_text().splitlines()
    )
    run(
        "./cli.sh",
        "target",
        "add",
        "foo-prod",
        "--project",
        "a23456789012345678901234567890",
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=a23456789012345678901234567890"
        in (Path.home() / ".config/gcp/foo-prod.env").read_text().splitlines()
    )


def test_target_add_rejects_an_invalid_project_id_before_writing():
    for invalid in [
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
    ]:
        result = run(
            "./cli.sh",
            "target",
            "add",
            "foo-dev",
            "--project",
            invalid,
            code=2,
            separate=True,
        )
        assert not result.stdout
        assert "A project ID has 6 to 30 lowercase letters" in result.stderr
        assert not (Path.home() / ".config").exists()


def test_target_add_project_prompts_for_a_name_and_defaults_to_the_project_id():
    stub_picker()
    result = run(
        "./cli.sh",
        "target",
        "add",
        "--project",
        "demo-project",
        separate=True,
        stdin="\n",
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=demo-project"
        in (Path.home() / ".config/gcp/demo-project.env").read_text().splitlines()
    )
    assert "gcp use demo-project" in result.stdout.splitlines()[-1]
    run(
        "./cli.sh",
        "target",
        "add",
        "--project",
        "demo-project",
        separate=True,
        stdin="batch\n",
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=demo-project"
        in (Path.home() / ".config/gcp/batch.env").read_text().splitlines()
    )
    assert not Path("calls").exists()


def test_target_add_name_offers_the_projects_with_their_targets_and_asks_for_no_name():
    stub_picker()
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (
        Path.home() / ".config/gcp/dev.env"
    ).write_text(r"""GOOGLE_CLOUD_PROJECT=beta-project
export GOOGLE_CLOUD_PROJECT="alpha-project" # active
MYSQL_PWD=demo-secret
touch executed
""")
    (Path.home() / ".config/gcp/dev-batch.env").write_text(
        "GOOGLE_CLOUD_PROJECT='alpha-project'\n"
    )
    (Path.home() / ".config/gcp/hidden.env").write_text(
        "GOOGLE_CLOUD_PROJECT=hidden-project\n"
    )
    result = run(
        "./cli.sh",
        "target",
        "add",
        "foo-prod",
        separate=True,
        GCP_TARGET="missing",
        CHOICE="beta-project",
    )
    assert (
        Path("table").read_text()
        == r"""PROJECT_ID     NAME        TARGETS
alpha-project  Alpha Team  dev, dev-batch
beta-project   Beta Team   -
"""
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=beta-project"
        in (Path.home() / ".config/gcp/foo-prod.env").read_text().splitlines()
    )
    assert "gcp use foo-prod" in result.stdout.splitlines()[-1]
    assert len(Path("calls").read_text().splitlines()) == 1
    assert "--env-file /dev/null" in Path("calls").read_text()
    assert "gcloud projects list" in Path("calls").read_text()
    assert "No target is selected" not in result.stderr
    assert "demo-secret" not in f"{result.stdout}{result.stderr}"
    assert not Path("executed").exists()


def test_target_add_picks_the_project_then_defaults_the_name_to_its_id():
    stub_picker()
    result = run(
        "./cli.sh", "target", "add", separate=True, stdin="\n", CHOICE="beta-project"
    )
    assert (
        "GOOGLE_CLOUD_PROJECT=beta-project"
        in (Path.home() / ".config/gcp/beta-project.env").read_text().splitlines()
    )
    assert "gcp use beta-project" in result.stdout.splitlines()[-1]
    assert not (Path.home() / ".config/gcp/alpha-project.env").exists()


def test_target_add_never_overwrites_a_name_given_at_the_prompt():
    stub_picker()
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=alpha-project\n"
    )
    result = run(
        "./cli.sh",
        "target",
        "add",
        code=1,
        separate=True,
        stdin="dev\n",
        CHOICE="beta-project",
    )
    assert "already exists" in result.stderr
    assert (
        Path.home() / ".config/gcp/dev.env"
    ).read_text() == "GOOGLE_CLOUD_PROJECT=alpha-project\n"


def test_target_add_stops_before_the_project_listing_when_the_name_is_taken_or_invalid(
    monkeypatch,
):
    stub_picker()
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/foo-dev.env").touch()
    monkeypatch.setenv("CHOICE", "alpha-project")
    result = run("./cli.sh", "target", "add", "foo-dev", code=1, separate=True)
    assert "already exists" in result.stderr
    for invalid in ["", "../escape"]:
        result = run("./cli.sh", "target", "add", invalid, code=2, separate=True)
        assert "A target needs a name" in result.stderr
    assert not Path("calls").exists()


def test_target_add_writes_nothing_on_cancellation_eof_or_an_invalid_name(monkeypatch):
    stub_picker()
    run("./cli.sh", "target", "add", code=130, stdin="\n")
    monkeypatch.setenv("CHOICE", "alpha-project")
    run("./cli.sh", "target", "add", code=1)
    result = run("./cli.sh", "target", "add", code=2, stdin="../escape\n")
    assert "A target needs a name" in result.stdout
    assert not (Path.home() / ".config").exists()


def test_target_add_treats_an_empty_project_as_an_invalid_id_and_not_as_a_request_for_the_picker():
    stub_picker()
    result = run(
        "./cli.sh",
        "target",
        "add",
        "--project",
        "",
        code=2,
        separate=True,
        stdin="dev\n",
        CHOICE="alpha-project",
    )
    assert "A project ID has 6 to 30 lowercase letters" in result.stderr
    assert not Path("calls").exists()
    assert not (Path.home() / ".config").exists()


def test_target_add_fails_without_a_picker_when_the_account_has_no_projects():
    stub_picker()
    Path("projects").write_text("")
    result = run("./cli.sh", "target", "add", "foo-dev", code=1, separate=True)
    assert "No projects found" in result.stderr
    assert not Path("table").exists()
    assert not (Path.home() / ".config").exists()


def test_a_failed_project_listing_never_offers_partial_results_or_creates_a_target():
    stub_picker()
    result = run(
        "./cli.sh",
        "target",
        "add",
        code=3,
        separate=True,
        stdin="dev\n",
        GCLOUD_EXIT="3",
        CHOICE="alpha-project",
    )
    assert "Project listing failed" in result.stderr
    assert not Path("table").exists()
    assert not (Path.home() / ".config").exists()
