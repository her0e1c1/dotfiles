import os
from pathlib import Path

import pytest

from ..support import DELETE, assert_ordered, deletions, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv(
        "SCOPE", "--project=demo-project --account=user@example.com --quiet"
    )
    monkeypatch.setenv(
        "REPOSITORIES",
        "projects/demo-project/locations/us/repositories/builds\nprojects/123456789/locations/asia-northeast1/repositories/builds",
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n' ;;
  "artifacts repositories list --location=all --verbosity=warning $SCOPE --format=get(name)")
    echo "Listing items under project demo-project" >&2
    if [[ ${PARTIAL:-} == yes ]]; then
      if [[ ${CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS:-} == never ]]; then
        echo "WARNING: Failed to list repositories for project demo-project in location us." >&2
      else
        echo '{"verbosity": "WARNING", "message": "Failed to list repositories"}' >&2
      fi
    fi
    echo "$REPOSITORIES"
    exit "${LIST_STATUS:-0}"
    ;;
  "artifacts repositories delete "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
""",
    )


def test_artifact_registry_previews_all_locations_including_identical_ids_in_different_locations():
    result = run(*DELETE, "artifacts")
    assert_ordered(
        result.stdout,
        "Artifact Registry repositories: 2",
        os.environ["REPOSITORIES"],
        "stored artifacts",
        "Dry run",
    )
    assert "[y/N]" not in result.stdout
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_one_confirmation_deletes_each_listed_repository_in_its_own_location_on_a_custom_target():
    output = terminal(
        *DELETE,
        "artifacts",
        "--execute",
        answers=["y"],
        GCP_TARGET="foo-dev",
    )
    assert (
        "Target: foo-dev   Project: demo-project   Account: user@example.com" in output
    )
    assert_ordered(output, "2 Artifact Registry repositories", "demo-project? [y/N]")
    assert (
        deletions()
        == f"artifacts repositories delete builds --location=us {os.environ['SCOPE']}\nartifacts repositories delete builds --location=asia-northeast1 {os.environ['SCOPE']}".splitlines()
    )


def test_an_empty_project_skips_confirmation_and_deletion():
    output = terminal(
        *DELETE,
        "artifacts",
        "--execute",
        REPOSITORIES="",
    )
    assert "Artifact Registry repositories: 0" in output
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_failed_listing_or_a_single_invalid_repository_blocks_the_entire_batch():
    output = terminal(
        *DELETE,
        "artifacts",
        "--execute",
        answers=["y"],
        code=3,
        LIST_STATUS="3",
    )
    assert "Listing items under project demo-project" in output
    output = terminal(
        *DELETE,
        "artifacts",
        "--execute",
        answers=["y"],
        code=1,
        PARTIAL="yes",
    )
    assert "Failed to list repositories" in output
    assert "[y/N]" not in output
    for invalid in [
        "projects/other-project/locations/us/repositories/builds",
        "projects/demo-project/locations//repositories/builds",
        "projects/demo-project/locations/--quiet/repositories/builds",
        "projects/demo-project/locations/us/packages/builds",
        "projects/demo-project/locations/us/repositories/builds/extra",
    ]:
        output = terminal(
            *DELETE,
            "artifacts",
            "--execute",
            answers=["y"],
            code=1,
            REPOSITORIES=os.environ["REPOSITORIES"] + "\n" + invalid,
        )
        assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_failed_repository_deletion_stops_before_the_next_location():
    terminal(
        *DELETE,
        "artifacts",
        "--execute",
        answers=["y"],
        code=7,
        DELETE_STATUS="7",
    )
    assert deletions() == [
        f"artifacts repositories delete builds --location=us {os.environ['SCOPE']}"
    ]
