import re
from pathlib import Path

import pytest

from ..support import run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.delenv("GCP_TARGET", raising=False)
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    stub(Path("bin/docker"), f'#!/bin/sh\ntouch "{Path.cwd()!s}/launched"\n')


def add_targets():
    (
        Path.home() / ".config/gcp/dev.env"
    ).write_text(r"""GOOGLE_CLOUD_PROJECT=old-project
export GOOGLE_CLOUD_PROJECT="alpha-project" # active
LOCATION=us-central1
CLUSTER_NAME=main
MYSQL_PWD=demo-secret
UNUSED='$(touch executed)'
""")
    (
        Path.home() / ".config/gcp/dev-batch.env"
    ).write_text(r"""GOOGLE_CLOUD_PROJECT='alpha-project'
export LOCATION="asia-northeast1-a"
CLUSTER_NAME=main
""")
    (Path.home() / ".config/gcp/empty.env").write_text(
        "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n"
    )


def test_target_list_distinguishes_locations_within_one_project_and_shows_for_missing_values():
    add_targets()
    result = run("gcp", "target", "list", separate=True)
    assert (
        result.stdout
        == r"""  NAME       PROJECT        LOCATION           CLUSTER
  dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -"""
    )


def test_target_list_accepts_spaced_assignments_with_crlf_and_skips_hidden_or_spaced_file_names():
    (Path.home() / ".config/gcp/dev.env").write_text(
        '  export GOOGLE_CLOUD_PROJECT = "alpha-project"  # selected\r\n'
    )
    (Path.home() / ".config/gcp/.hidden.env").touch()
    (Path.home() / ".config/gcp/two words.env").touch()
    result = run("gcp", "target", "list", separate=True)
    assert (
        result.stdout
        == "  NAME  PROJECT        LOCATION  CLUSTER\n  dev   alpha-project  -         -"
    )


def test_target_without_a_command_marks_only_the_selected_target():
    add_targets()
    result = run("gcp", "target", separate=True, GCP_TARGET="dev")
    assert (
        result.stdout
        == r"""  NAME       PROJECT        LOCATION           CLUSTER
* dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -"""
    )


def test_a_selected_target_without_a_file_marks_nothing():
    add_targets()
    result = run("gcp", "target", "list", separate=True, GCP_TARGET="missing")
    assert "alpha-project" in result.stdout
    assert "*" not in result.stdout


def test_target_list_marks_only_the_exact_name_when_two_targets_look_like_the_same_number():
    (Path.home() / ".config/gcp/01.env").touch()
    (Path.home() / ".config/gcp/1.env").touch()
    result = run("gcp", "target", "list", separate=True, GCP_TARGET="01")
    assert (
        result.stdout
        == r"""  NAME  PROJECT  LOCATION  CLUSTER
* 01    -        -         -
  1     -        -         -"""
    )


def test_target_list_prints_no_other_value_runs_no_target_file_and_starts_no_container():
    add_targets()
    result = run("gcp", "target", "list", separate=True)
    assert "demo-secret" not in f"{result.stdout}{result.stderr}"
    assert not Path("executed").exists()
    assert not Path("launched").exists()


def test_target_list_says_how_to_add_a_target_when_there_is_none():
    result = run("gcp", "target", "list", separate=True)
    assert not result.stdout
    assert "gcp target add" in result.stderr


def stub_projects():
    Path("projects").write_text("alpha-project\tAlpha Team\nbeta-project\tBeta Team\n")
    stub(
        Path("bin/docker"),
        r"""#!/bin/bash
echo "$*" >>calls
cat projects
exit "${GCLOUD_EXIT:-0}"
""",
    )


def test_target_list_all_adds_the_project_names_and_the_projects_without_a_target():
    add_targets()
    (Path.home() / ".config/gcp/hidden.env").write_text(
        "GOOGLE_CLOUD_PROJECT=hidden-project\n"
    )
    stub_projects()
    result = run("gcp", "target", "list", "--all", separate=True, GCP_TARGET="dev")
    assert (
        result.stdout
        == r"""  NAME       PROJECT         LOCATION           CLUSTER  PROJECT_NAME
* dev        alpha-project   us-central1        main     Alpha Team
  dev-batch  alpha-project   asia-northeast1-a  main     Alpha Team
  empty      -               -                  -        -
  hidden     hidden-project  -                  -        -
  -          beta-project    -                  -        Beta Team"""
    )
    assert len(Path("calls").read_text().splitlines()) == 1
    assert "gcloud projects list" in Path("calls").read_text()


def test_target_list_all_shows_the_projects_before_the_first_target_exists_whatever_gcp_target_says():
    stub_projects()
    result = run("gcp", "target", "list", "--all", separate=True, GCP_TARGET="missing")
    assert (
        result.stdout
        == r"""  NAME  PROJECT        LOCATION  CLUSTER  PROJECT_NAME
  -     alpha-project  -         -        Alpha Team
  -     beta-project   -         -        Beta Team"""
    )
    assert not result.stderr


def test_target_list_all_fails_without_a_partial_table_when_the_project_listing_fails():
    add_targets()
    stub_projects()
    result = run(
        "gcp", "target", "list", "--all", code=3, separate=True, GCLOUD_EXIT="3"
    )
    assert not result.stdout


def test_target_list_all_keeps_the_targets_when_the_account_has_no_projects():
    add_targets()
    stub_projects()
    Path("projects").write_text("")
    result = run("gcp", "target", "list", "--all", separate=True)
    assert re.search(
        "^  dev +alpha-project +us-central1 +main +-$", result.stdout, re.MULTILINE
    )


def test_target_list_keeps_numeric_names_distinct_and_excludes_secret_values():
    (Path.home() / ".config/gcp/01.env").write_text(
        "GOOGLE_CLOUD_PROJECT=one-project\nMYSQL_PWD=top-secret\n"
    )
    (Path.home() / ".config/gcp/1.env").write_text(
        "GOOGLE_CLOUD_PROJECT=other-project\n"
    )
    result = run("gcp", "target", "list", separate=True, GCP_TARGET="01")
    assert re.search("^\\* 01 +one-project ", result.stdout, re.MULTILINE)
    assert re.search("^  1 +other-project ", result.stdout, re.MULTILINE)
    assert "top-secret" not in f"{result.stdout}{result.stderr}"
    assert not Path("launched").exists()


def test_invalid_target_is_isolated_without_a_docker_daemon_or_secret_output(
    monkeypatch,
):
    monkeypatch.setenv("DOCKER_HOST", "unix:///nonexistent/docker.sock")
    targets = Path.home() / ".config/gcp"
    (targets / "broken.env").write_text('MYSQL_PWD="private\n')
    (targets / "dev.env").write_text("GOOGLE_CLOUD_PROJECT=demo-project\n")
    result = run("gcp", "target", "list", separate=True)
    assert re.search(r"broken +<invalid>", result.stdout)
    assert re.search(r"dev +demo-project", result.stdout)
    assert not result.stderr
    assert "private" not in result.stdout
    assert not Path("launched").exists()
