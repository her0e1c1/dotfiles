import os
from pathlib import Path

import pytest

from ..support import DELETE, assert_ordered, deletions, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_RUN_NAMESPACE", "other-project")
    monkeypatch.setenv("CLOUDSDK_RUN_PLATFORM", "gke")
    monkeypatch.setenv(
        "SCOPE", "--project=demo-project --account=user@example.com --quiet"
    )
    monkeypatch.setenv("MULTI", "123456789|edge|us-central1,europe-west1")
    monkeypatch.setenv(
        "SERVICES",
        r"""123456789|edge|global|parent-id
123456789|edge|us-central1|parent-id
123456789|edge|europe-west1|parent-id
123456789|edge|asia-east1|
demo-project|web|us-central1|
123456789|web|asia-east1|""",
    )
    monkeypatch.setenv(
        "JOBS", "123456789|edge|us-central1\ndemo-project|batch|us-west1"
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com; exit 0 ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n'; exit 0 ;;
esac
[[ $CLOUDSDK_RUN_PLATFORM == managed && $CLOUDSDK_RUN_NAMESPACE == demo-project ]] || exit 63
if [[ $3 == list ]]; then
  [[ $CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS == never ]] || exit 64
  if [[ ${PARTIAL:-} == "$2" ]]; then
    echo 'WARNING: The following Cloud Run regions did not respond: us-west1. List results may be incomplete.' >&2
  fi
  prefix="--verbosity=warning $SCOPE --format=get[separator=\"|\"](metadata.namespace,metadata.name,"
  case "$*" in
    "run multi-region-services list ${prefix}"'metadata.annotations."run.googleapis.com/regions")') echo "$MULTI" ;;
    "run services list ${prefix}"'region,metadata.labels."run.googleapis.com/multi-region-id")') echo "$SERVICES" ;;
    "run jobs list ${prefix}region)") echo "$JOBS" ;;
    *) exit 65 ;;
  esac
  [[ ${FAIL_LIST:-} != "$2" ]] || exit 4
elif [[ $3 == delete ]]; then
  [[ ${FAIL_DELETE:-} != "$2" ]] || exit 7
else
  exit 66
fi
""",
    )


def test_cloud_run_previews_services_and_jobs_by_region_and_counts_a_multi_region_service_once():
    result = run(*DELETE, "cloudrun")
    assert (
        "Target: dev   Project: demo-project   Account: user@example.com"
        in result.stdout
    )
    assert_ordered(
        result.stdout,
        "Cloud Run services: 4",
        "us-central1,europe-west1/edge (multi-region)",
        "asia-east1/edge",
        "us-central1/web",
        "asia-east1/web",
    )
    assert_ordered(
        result.stdout, "Cloud Run jobs: 2", "us-central1/edge", "us-west1/batch"
    )
    assert_ordered(result.stdout, "all revisions", "running executions", "Dry run")
    assert "[y/N]" not in result.stdout
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_one_approval_deletes_the_parent_and_independent_services_before_the_jobs_under_the_selected_project():
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["Y"],
        GCP_TARGET="foo-dev",
    )
    assert "4 Cloud Run services and 2 jobs in demo-project? [y/N]" in output
    assert (
        deletions()
        == f"run multi-region-services delete edge {os.environ['SCOPE']}\nrun services delete edge --region=asia-east1 {os.environ['SCOPE']}\nrun services delete web --region=us-central1 {os.environ['SCOPE']}\nrun services delete web --region=asia-east1 {os.environ['SCOPE']}\nrun jobs delete edge --region=us-central1 {os.environ['SCOPE']}\nrun jobs delete batch --region=us-west1 {os.environ['SCOPE']}".splitlines()
    )


def test_cloud_run_skips_an_empty_project_and_respects_cancellation():
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        MULTI="",
        SERVICES="",
        JOBS="",
    )
    assert "Nothing to delete." in output
    assert "[y/N]" not in output
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["n"],
        code=1,
    )
    assert "Cancelled. Nothing deleted." in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_project_with_only_jobs_needs_no_default_region():
    terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        MULTI="",
        SERVICES="",
        JOBS="123456789|batch|europe-west12",
    )
    assert deletions() == [
        f"run jobs delete batch --region=europe-west12 {os.environ['SCOPE']}"
    ]


def test_failed_or_partial_cloud_run_listings_prevent_every_deletion_even_when_some_rows_were_returned():
    for kind in ["multi-region-services", "services", "jobs"]:
        output = terminal(
            *DELETE,
            "cloudrun",
            "--execute",
            answers=["y"],
            code=4,
            FAIL_LIST=kind,
        )
        assert "[y/N]" not in output
        output = terminal(
            *DELETE,
            "cloudrun",
            "--execute",
            answers=["y"],
            code=1,
            PARTIAL=kind,
        )
        assert "regions did not respond" in output
        assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_foreign_malformed_or_unaccounted_cloud_run_resources_stop_the_batch_before_confirmation():
    for invalid in [
        "other-project|web|us-west1",
        "987654321|web|us-west1",
        "123456789|--help|asia-east1",
        "123456789|a/b|asia-east1",
        "123456789|web|",
        "123456789|web|--quiet",
        "123456789|web|us-east1|unknown-parent",
        "123456789|abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwx|us-west1",
    ]:
        output = terminal(
            *DELETE,
            "cloudrun",
            "--execute",
            answers=["y"],
            code=1,
            SERVICES=os.environ["SERVICES"] + "\n" + invalid,
        )
        assert "[y/N]" not in output
    terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        code=1,
        MULTI="123456789|edge|us-central1,",
    )
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        code=1,
        JOBS="other-project|batch|us-central1",
    )
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_duplicate_cloud_run_targets_cannot_trigger_a_second_deletion():
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        code=1,
        MULTI=os.environ["MULTI"] + "\n123456789|edge|asia-east1",
    )
    assert "Duplicate Cloud Run resource" in output
    output = terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        code=1,
        JOBS=os.environ["JOBS"] + "\n123456789|batch|us-west1",
    )
    assert "Duplicate Cloud Run resource" in output
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_cloud_run_stops_on_the_first_failed_delete_and_returns_its_status():
    terminal(
        *DELETE,
        "cloudrun",
        "--execute",
        answers=["y"],
        code=7,
        FAIL_DELETE="services",
    )
    assert (
        deletions()
        == f"run multi-region-services delete edge {os.environ['SCOPE']}\nrun services delete edge --region=asia-east1 {os.environ['SCOPE']}".splitlines()
    )
