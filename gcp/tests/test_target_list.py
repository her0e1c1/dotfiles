import re
from pathlib import Path

import pytest

LISTING = (
    "gcloud",
    "projects",
    "list",
    "--sort-by=projectId",
    "--format=value(projectId,name)",
)
PROJECTS = "alpha-project\tAlpha Team\nbeta-project\tBeta Team\n"


@pytest.fixture(autouse=True)
def prepare(home, fake_cloud):
    fake_cloud.reply(*LISTING, stdout=PROJECTS)


def target(name):
    return Path.home() / ".config/gcp" / f"{name}.env"


def add_targets():
    target("dev").write_text(r"""GOOGLE_CLOUD_PROJECT=old-project
GOOGLE_CLOUD_PROJECT=alpha-project
LOCATION=us-central1
CLUSTER_NAME=main
MYSQL_PWD=demo-secret
UNUSED="$(touch executed)"
""")
    target("dev-batch").write_text(r"""GOOGLE_CLOUD_PROJECT=alpha-project
LOCATION=asia-northeast1-a
CLUSTER_NAME=main
""")
    target("empty").write_text("# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n")


def test_target_list_distinguishes_locations_within_one_project_and_shows_for_missing_values(
    gcp, capsys
):
    add_targets()
    assert gcp("target", "list") == 0
    assert (
        capsys.readouterr().out
        == r"""  NAME       PROJECT        LOCATION           CLUSTER
  dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -
"""
    )


def test_target_without_a_command_marks_only_the_selected_target(
    gcp, capsys, monkeypatch
):
    add_targets()
    monkeypatch.setenv("GCP_TARGET", "dev")
    assert gcp("target") == 0
    assert (
        capsys.readouterr().out
        == r"""  NAME       PROJECT        LOCATION           CLUSTER
* dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -
"""
    )


def test_a_selected_target_without_a_file_marks_nothing(gcp, capsys, monkeypatch):
    add_targets()
    monkeypatch.setenv("GCP_TARGET", "missing")
    assert gcp("target", "list") == 0
    out = capsys.readouterr().out
    assert "alpha-project" in out
    assert "*" not in out


def test_target_list_marks_only_the_exact_name_when_two_targets_look_like_the_same_number(
    gcp, capsys, monkeypatch
):
    target("01").touch()
    target("1").touch()
    monkeypatch.setenv("GCP_TARGET", "01")
    assert gcp("target", "list") == 0
    assert (
        capsys.readouterr().out
        == r"""  NAME  PROJECT  LOCATION  CLUSTER
* 01    -        -         -
  1     -        -         -
"""
    )


def test_target_list_prints_no_other_value_and_skips_project_lookup(
    gcp, capsys, fake_cloud
):
    add_targets()
    assert gcp("target", "list") == 0
    out, err = capsys.readouterr()
    assert "demo-secret" not in out + err
    assert not fake_cloud.calls


def test_target_list_says_how_to_add_a_target_when_there_is_none(gcp, capsys):
    assert gcp("target", "list") == 0
    out, err = capsys.readouterr()
    assert not out
    assert "gcp target add" in err


def test_target_list_all_adds_the_project_names_and_the_projects_without_a_target(
    gcp, capsys, fake_cloud, monkeypatch
):
    add_targets()
    target("hidden").write_text("GOOGLE_CLOUD_PROJECT=hidden-project\n")
    monkeypatch.setenv("GCP_TARGET", "dev")
    assert gcp("target", "list", "--all") == 0
    assert (
        capsys.readouterr().out
        == r"""  NAME       PROJECT         LOCATION           CLUSTER  PROJECT_NAME
* dev        alpha-project   us-central1        main     Alpha Team
  dev-batch  alpha-project   asia-northeast1-a  main     Alpha Team
  empty      -               -                  -        -
  hidden     hidden-project  -                  -        -
  -          beta-project    -                  -        Beta Team
"""
    )
    assert fake_cloud.calls == [LISTING]


def test_target_list_all_shows_the_projects_before_the_first_target_exists_whatever_gcp_target_says(
    gcp, capsys, monkeypatch
):
    monkeypatch.setenv("GCP_TARGET", "missing")
    assert gcp("target", "list", "--all") == 0
    out, err = capsys.readouterr()
    assert (
        out
        == r"""  NAME  PROJECT        LOCATION  CLUSTER  PROJECT_NAME
  -     alpha-project  -         -        Alpha Team
  -     beta-project   -         -        Beta Team
"""
    )
    assert not err


def test_target_list_all_fails_without_a_partial_table_when_the_project_listing_fails(
    gcp, capsys, fake_cloud
):
    add_targets()
    fake_cloud.reply(*LISTING, stdout=PROJECTS, code=3)
    assert gcp("target", "list", "--all") == 3
    assert not capsys.readouterr().out


def test_target_list_all_keeps_the_targets_when_the_account_has_no_projects(
    gcp, capsys, fake_cloud
):
    add_targets()
    fake_cloud.reply(*LISTING)
    assert gcp("target", "list", "--all") == 0
    assert re.search(
        "^  dev +alpha-project +us-central1 +main +-$",
        capsys.readouterr().out,
        re.MULTILINE,
    )


def test_target_list_keeps_numeric_names_distinct_and_excludes_secret_values(
    gcp, capsys, fake_cloud, monkeypatch
):
    target("01").write_text("GOOGLE_CLOUD_PROJECT=one-project\nMYSQL_PWD=top-secret\n")
    target("1").write_text("GOOGLE_CLOUD_PROJECT=other-project\n")
    monkeypatch.setenv("GCP_TARGET", "01")
    assert gcp("target", "list") == 0
    out, err = capsys.readouterr()
    assert re.search("^\\* 01 +one-project ", out, re.MULTILINE)
    assert re.search("^  1 +other-project ", out, re.MULTILINE)
    assert "top-secret" not in out + err
    assert not fake_cloud.calls
