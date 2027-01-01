import pytest

from .support import assert_ordered

SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")
RUN = ("CLOUDSDK_RUN_PLATFORM=managed", "CLOUDSDK_RUN_NAMESPACE=demo-project")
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
FIELDS = {
    "multi-region-services": 'metadata.annotations."run.googleapis.com/regions"',
    "services": 'region,metadata.labels."run.googleapis.com/multi-region-id"',
    "jobs": "region",
}
MULTI = ("123456789|edge|us-central1,europe-west1",)
SERVICES = (
    "123456789|edge|global|parent-id",
    "123456789|edge|us-central1|parent-id",
    "123456789|edge|europe-west1|parent-id",
    "123456789|edge|asia-east1|",
    "demo-project|web|us-central1|",
    "123456789|web|asia-east1|",
)
JOBS = ("123456789|edge|us-central1", "demo-project|batch|us-west1")
LINES = {"multi-region-services": MULTI, "services": SERVICES, "jobs": JOBS}
PARTIAL = "WARNING: The following Cloud Run regions did not respond: us-west1. List results may be incomplete.\n"


def listing(kind):
    return (
        "env",
        "CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS=never",
        *RUN,
        "gcloud",
        "run",
        kind,
        "list",
        "--verbosity=warning",
        *SCOPE,
        f'--format=get[separator="|"](metadata.namespace,metadata.name,{FIELDS[kind]})',
    )


def deletion(kind, name, *flags):
    return ("env", *RUN, "gcloud", "run", kind, "delete", name, *flags, *SCOPE)


def rows(fake_cloud, kind, *lines, code=0, stderr=""):
    fake_cloud.reply(*listing(kind), stdout="\n".join(lines), code=code, stderr=stderr)


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(DELETE_ENABLED="ON")
    write_target("foo-dev", DELETE_ENABLED="ON")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(*DESCRIBE, stdout="demo-project\t123456789\n")
    for kind, lines in LINES.items():
        rows(fake_cloud, kind, *lines)
    for kind in FIELDS:
        fake_cloud.reply("env", *RUN, "gcloud", "run", kind, "delete")


def test_cloud_run_previews_services_and_jobs_by_region_and_counts_a_multi_region_service_once(
    fake_cloud, gcp, prompts, capsys
):
    assert gcp("delete", "cloudrun") == 0
    out = capsys.readouterr().out
    assert "Target: dev   Project: demo-project   Account: user@example.com" in out
    assert_ordered(
        out,
        "Cloud Run services: 4",
        "us-central1,europe-west1/edge (multi-region)",
        "asia-east1/edge",
        "us-central1/web",
        "asia-east1/web",
    )
    assert_ordered(out, "Cloud Run jobs: 2", "us-central1/edge", "us-west1/batch")
    assert_ordered(out, "all revisions", "running executions", "Dry run")
    assert not prompts
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        AUTH,
        DESCRIBE,
        listing("multi-region-services"),
        listing("services"),
        listing("jobs"),
    ]


@pytest.mark.parametrize("answer", (b"y\n", b"Y\n"))
def test_one_approval_deletes_the_parent_and_independent_services_before_the_jobs_under_the_selected_project(
    fake_cloud, gcp, prompts, monkeypatch, answer
):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    prompts.answers.append(answer)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 0
    (prompt,) = prompts
    assert prompt.endswith("4 Cloud Run services and 2 jobs in demo-project? [y/N] ")
    assert fake_cloud.commands("delete") == [
        deletion("multi-region-services", "edge"),
        deletion("services", "edge", "--region=asia-east1"),
        deletion("services", "web", "--region=us-central1"),
        deletion("services", "web", "--region=asia-east1"),
        deletion("jobs", "edge", "--region=us-central1"),
        deletion("jobs", "batch", "--region=us-west1"),
    ]


def test_cloud_run_skips_an_empty_project(fake_cloud, gcp, prompts, capsys):
    for kind in FIELDS:
        rows(fake_cloud, kind)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 0
    assert "Nothing to delete." in capsys.readouterr().out
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_cloud_run_respects_cancellation(fake_cloud, gcp, prompts, capsys):
    prompts.answers.append(b"n\n")
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 1
    assert "Cancelled. Nothing deleted." in capsys.readouterr().err
    assert len(prompts) == 1
    assert not fake_cloud.commands("delete")


def test_a_project_with_only_jobs_needs_no_default_region(fake_cloud, gcp, prompts):
    rows(fake_cloud, "multi-region-services")
    rows(fake_cloud, "services")
    rows(fake_cloud, "jobs", "123456789|batch|europe-west12")
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 0
    assert fake_cloud.commands("delete") == [
        deletion("jobs", "batch", "--region=europe-west12")
    ]


@pytest.mark.parametrize("kind", FIELDS)
def test_a_failed_cloud_run_listing_prevents_every_deletion_even_when_some_rows_were_returned(
    fake_cloud, gcp, prompts, kind
):
    rows(fake_cloud, kind, *LINES[kind], code=4)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 4
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize("kind", FIELDS)
def test_a_partial_cloud_run_listing_prevents_every_deletion(
    fake_cloud, gcp, prompts, capsys, kind
):
    rows(fake_cloud, kind, *LINES[kind], stderr=PARTIAL)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 1
    assert "regions did not respond" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(
    ("kind", "lines"),
    (
        *(
            ("services", (*SERVICES, invalid))
            for invalid in (
                "other-project|web|us-west1",
                "987654321|web|us-west1",
                "123456789|--help|asia-east1",
                "123456789|a/b|asia-east1",
                "123456789|web|",
                "123456789|web|--quiet",
                "123456789|web|us-east1|unknown-parent",
                "123456789|abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwx|us-west1",
            )
        ),
        ("multi-region-services", ("123456789|edge|us-central1,",)),
        ("jobs", ("other-project|batch|us-central1",)),
    ),
)
def test_foreign_malformed_or_unaccounted_cloud_run_resources_stop_the_batch_before_confirmation(
    fake_cloud, gcp, prompts, kind, lines
):
    rows(fake_cloud, kind, *lines)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 1
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(
    ("kind", "lines"),
    (
        ("multi-region-services", (*MULTI, "123456789|edge|asia-east1")),
        ("jobs", (*JOBS, "123456789|batch|us-west1")),
    ),
)
def test_duplicate_cloud_run_targets_cannot_trigger_a_second_deletion(
    fake_cloud, gcp, prompts, capsys, kind, lines
):
    rows(fake_cloud, kind, *lines)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 1
    assert "Duplicate Cloud Run resource" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_cloud_run_stops_on_the_first_failed_delete_and_returns_its_status(
    fake_cloud, gcp, prompts
):
    fake_cloud.reply("env", *RUN, "gcloud", "run", "services", "delete", code=7)
    assert gcp("delete", "cloudrun", "--execute", tty=True) == 7
    assert fake_cloud.commands("delete") == [
        deletion("multi-region-services", "edge"),
        deletion("services", "edge", "--region=asia-east1"),
    ]
