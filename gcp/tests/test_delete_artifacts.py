import pytest

from .support import assert_ordered

SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")
AUTH = (
    "gcloud",
    "auth",
    "list",
    "--filter=status:ACTIVE",
    "--format=value(account)",
)
DESCRIBE = (
    "gcloud",
    "projects",
    "describe",
    "demo-project",
    *SCOPE,
    "--format=value(projectId,projectNumber)",
)
LISTING = (
    "env",
    "CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS=never",
    "gcloud",
    "artifacts",
    "repositories",
    "list",
    "--location=all",
    "--verbosity=warning",
    *SCOPE,
    "--format=get(name)",
)
PROGRESS = "Listing items under project demo-project\n"
REPOSITORIES = (
    "projects/demo-project/locations/us/repositories/builds",
    "projects/123456789/locations/asia-northeast1/repositories/builds",
)


def deletion(location):
    return (
        "gcloud",
        "artifacts",
        "repositories",
        "delete",
        "builds",
        f"--location={location}",
        *SCOPE,
    )


def repositories(fake_cloud, *names, code=0, stderr=PROGRESS):
    fake_cloud.reply(*LISTING, stdout="\n".join(names), code=code, stderr=stderr)


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(DELETE_ENABLED="ON")
    write_target("foo-dev", DELETE_ENABLED="ON")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(*DESCRIBE, stdout="demo-project\t123456789\n")
    repositories(fake_cloud, *REPOSITORIES)
    fake_cloud.reply("gcloud", "artifacts", "repositories", "delete")


def test_artifact_registry_previews_all_locations_including_identical_ids_in_different_locations(
    fake_cloud, gcp, prompts, capsys
):
    assert gcp("delete", "artifacts") == 0
    assert_ordered(
        capsys.readouterr().out,
        "Artifact Registry repositories: 2",
        "\n".join(REPOSITORIES),
        "stored artifacts",
        "Dry run",
    )
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH, DESCRIBE, LISTING]


def test_one_confirmation_deletes_each_listed_repository_in_its_own_location_on_a_custom_target(
    fake_cloud, gcp, prompts, capsys, monkeypatch
):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    assert gcp("delete", "artifacts", "--execute", tty=True) == 0
    assert (
        "Target: foo-dev   Project: demo-project   Account: user@example.com"
        in capsys.readouterr().out
    )
    (prompt,) = prompts
    assert_ordered(prompt, "2 Artifact Registry repositories", "demo-project? [y/N]")
    assert fake_cloud.commands("delete") == [
        deletion("us"),
        deletion("asia-northeast1"),
    ]


def test_an_empty_project_skips_confirmation_and_deletion(
    fake_cloud, gcp, prompts, capsys
):
    repositories(fake_cloud)
    assert gcp("delete", "artifacts", "--execute", tty=True) == 0
    assert "Artifact Registry repositories: 0" in capsys.readouterr().out
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_failed_listing_blocks_the_entire_batch(fake_cloud, gcp, prompts, capsys):
    repositories(fake_cloud, *REPOSITORIES, code=3)
    assert gcp("delete", "artifacts", "--execute", tty=True) == 3
    assert PROGRESS in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_partial_listing_blocks_the_entire_batch(fake_cloud, gcp, prompts, capsys):
    repositories(
        fake_cloud,
        *REPOSITORIES,
        stderr=PROGRESS
        + "WARNING: Failed to list repositories for project demo-project in location us.\n",
    )
    assert gcp("delete", "artifacts", "--execute", tty=True) == 1
    assert "Failed to list repositories" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(
    "invalid",
    (
        "projects/other-project/locations/us/repositories/builds",
        "projects/demo-project/locations//repositories/builds",
        "projects/demo-project/locations/--quiet/repositories/builds",
        "projects/demo-project/locations/us/packages/builds",
        "projects/demo-project/locations/us/repositories/builds/extra",
    ),
)
def test_a_single_invalid_repository_blocks_the_entire_batch(
    fake_cloud, gcp, prompts, invalid
):
    repositories(fake_cloud, *REPOSITORIES, invalid)
    assert gcp("delete", "artifacts", "--execute", tty=True) == 1
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_failed_repository_deletion_stops_before_the_next_location(
    fake_cloud, gcp, prompts
):
    fake_cloud.reply("gcloud", "artifacts", "repositories", "delete", code=7)
    assert gcp("delete", "artifacts", "--execute", tty=True) == 7
    assert fake_cloud.commands("delete") == [deletion("us")]
