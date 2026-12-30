import pytest


@pytest.fixture
def listings(cloud, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_RUN_NAMESPACE", "other-project")
    monkeypatch.setenv("CLOUDSDK_RUN_PLATFORM", "gke")
    fields = {
        "multi-region-services": 'metadata.annotations."run.googleapis.com/regions"',
        "services": 'region,metadata.labels."run.googleapis.com/multi-region-id"',
        "jobs": "region",
    }
    commands = {
        kind: f'run {kind} list --verbosity=warning {cloud.scope} --format=get[separator="|"](metadata.namespace,metadata.name,{field})'
        for kind, field in fields.items()
    }
    cloud.responses[commands["multi-region-services"]] = "123456789|edge|us-central1,europe-west1"
    cloud.responses[commands["services"]] = """123456789|edge|global|parent-id
123456789|edge|us-central1|parent-id
123456789|edge|europe-west1|parent-id
123456789|edge|asia-east1|
demo-project|web|us-central1|
123456789|web|asia-east1|"""
    cloud.responses[commands["jobs"]] = "123456789|edge|us-central1\ndemo-project|batch|us-west1"
    return commands


def test_counts_each_service_once(cloud, listings):
    output = cloud.invoke("cloudrun")
    assert "Target: dev   Project: demo-project   Account: user@example.com" in output
    assert (
        """Cloud Run services: 4
us-central1,europe-west1/edge (multi-region)
asia-east1/edge
us-central1/web
asia-east1/web
Cloud Run jobs: 2
us-central1/edge
us-west1/batch"""
        in output
    )
    assert "all revisions" in output and "running executions" in output and "Dry run" in output


@pytest.mark.parametrize("code", [0, 7])
def test_cloud_run_deletes_parents_then_independent_services_then_jobs(cloud, listings, code):
    expected = [
        f"run multi-region-services delete edge {cloud.scope}",
        f"run services delete edge --region=asia-east1 {cloud.scope}",
        f"run services delete web --region=us-central1 {cloud.scope}",
        f"run services delete web --region=asia-east1 {cloud.scope}",
        f"run jobs delete edge --region=us-central1 {cloud.scope}",
        f"run jobs delete batch --region=us-west1 {cloud.scope}",
    ]
    cloud.failures[expected[1]] = code
    output = cloud.invoke("cloudrun", answers=["Y"], code=code)
    assert "4 Cloud Run services and 2 jobs in demo-project? [y/N]" in output
    assert cloud.deletes == (expected[:2] if code else expected)


def test_empty_or_cancelled_cloud_run_does_nothing(cloud, listings):
    for listing in listings.values():
        cloud.responses[listing] = ""
    assert "Nothing to delete" in cloud.invoke("cloudrun", answers=[])
    assert not cloud.prompts
    cloud.responses[listings["jobs"]] = "123456789|batch|europe-west12"
    assert "Cancelled" in cloud.invoke("cloudrun", answers=["n"], code=1)
    assert not cloud.deletes


def test_jobs_only_project_needs_no_default_region(cloud, listings):
    cloud.responses[listings["multi-region-services"]] = ""
    cloud.responses[listings["services"]] = ""
    cloud.responses[listings["jobs"]] = "123456789|batch|europe-west12"
    cloud.invoke("cloudrun", answers=["y"])
    assert cloud.deletes == [f"run jobs delete batch --region=europe-west12 {cloud.scope}"]


@pytest.mark.parametrize("kind", ["multi-region-services", "services", "jobs"])
def test_failed_or_partial_cloud_run_results_stop_before_prompt(cloud, listings, kind):
    cloud.failures[listings[kind]] = 4
    cloud.invoke("cloudrun", answers=[], code=4)
    cloud.failures.clear()
    cloud.diagnostics[listings[kind]] = (
        "WARNING: The following Cloud Run regions did not respond: us-west1.\n"
    )
    assert "regions did not respond" in cloud.invoke("cloudrun", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize(
    "kind,invalid",
    [
        ("services", "other-project|web|us-west1"),
        ("services", "987654321|web|us-west1"),
        ("services", "123456789|--help|asia-east1"),
        ("services", "123456789|a/b|asia-east1"),
        ("services", "123456789|web|"),
        ("services", "123456789|web|--quiet"),
        ("services", "123456789|web|us-east1|unknown-parent"),
        ("services", "123456789|abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwx|us-west1"),
        ("multi-region-services", "123456789|edge|us-central1,"),
        ("jobs", "other-project|batch|us-central1"),
    ],
)
def test_foreign_or_invalid_resources_abort_the_batch(cloud, listings, kind, invalid):
    cloud.responses[listings[kind]] += "\n" + invalid
    cloud.invoke("cloudrun", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize(
    "kind,duplicate",
    [
        ("multi-region-services", "123456789|edge|asia-east1"),
        ("jobs", "123456789|batch|us-west1"),
    ],
)
def test_duplicate_cloud_run_resources_are_rejected(cloud, listings, kind, duplicate):
    cloud.responses[listings[kind]] += "\n" + duplicate
    output = cloud.invoke("cloudrun", answers=[], code=1)
    assert "Duplicate Cloud Run resource" in output
    assert not cloud.prompts and not cloud.deletes
