import pytest


@pytest.fixture
def owner(cloud):
    command = (
        f"storage buckets describe gs://bucket --raw --format=value(projectNumber) {cloud.scope}"
    )
    cloud.responses[command] = "123456789"
    return command


@pytest.mark.parametrize("value", ["", "OFF", "on", "true", "1"])
def test_requires_exact_opt_in(cloud, monkeypatch, value):
    monkeypatch.setenv("DELETE_ENABLED", value)
    for answers in (None, []):
        assert "DELETE_ENABLED=ON" in cloud.invoke(
            "gcs-object", "gs://bucket/key", answers=answers, code=1
        )
    assert not cloud.calls


@pytest.mark.parametrize(
    "mode,uri,listing,removal",
    [
        (
            "object",
            "gs://bucket/tmp/a",
            "objects describe gs://bucket/tmp/a --format=value(storage_url)",
            "gs://bucket/tmp/a",
        ),
        ("prefix", "gs://bucket/tmp/", "ls gs://bucket/tmp/**", "gs://bucket/tmp/**"),
        (
            "bucket",
            "gs://bucket",
            "ls --all-versions --recursive gs://bucket",
            "--recursive gs://bucket",
        ),
        (
            "bucket",
            "gs://bucket/",
            "ls --all-versions --recursive gs://bucket/",
            "--recursive gs://bucket/",
        ),
    ],
)
def test_storage_preview_and_confirmation(cloud, owner, monkeypatch, mode, uri, listing, removal):
    monkeypatch.setenv("GCP_TARGET", "prod")
    cloud.responses[f"storage {listing} {cloud.scope}"] = "listed-object"
    preview = cloud.invoke(f"gcs-{mode}", uri)
    assert "listed-object" in preview
    assert "Target: prod   Project: demo-project   Account: user@example.com" in preview
    assert "Dry run" in preview
    output = cloud.invoke(f"gcs-{mode}", uri, answers=["Y"])
    assert f"Delete {mode} {uri}? [y/N]" in output
    assert cloud.deletes == [f"storage rm {removal} {cloud.scope}"]


@pytest.mark.parametrize(
    "mode,paths",
    [
        ("prefix", ["", "/", "//tmp/", "/tmp", "/*/", "/tmp?/", "/[x]/"]),
        ("object", ["", "/", "/tmp/", "/tmp/*", "/tmp/a#12", "/x\ny"]),
        ("bucket", ["//", "/tmp", "*", "#10"]),
    ],
)
def test_mode_mismatch_or_wildcards_stop_before_request(cloud, mode, paths):
    for path in paths:
        cloud.invoke(f"gcs-{mode}", f"gs://bucket{path}", code=1)
    assert not cloud.calls


def test_foreign_bucket_stops_before_listing(cloud, owner):
    cloud.responses[owner] = "124"
    output = cloud.invoke("gcs-prefix", "gs://bucket/tmp/", answers=[], code=1)
    assert "does not belong to project demo-project" in output
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize("answer", [None, "", "n", "N", "yes", " y", "invalid"])
def test_failed_preview_or_wrong_confirmation_cancels(cloud, owner, answer):
    listing = f"storage ls gs://bucket/tmp/** {cloud.scope}"
    cloud.responses[listing] = "listed-object"
    if answer is None:
        cloud.failures[listing] = 1
    output = cloud.invoke("gcs-prefix", "gs://bucket/tmp/", answers=[answer], code=1)
    if answer is None:
        assert not cloud.prompts
    else:
        assert "Cancelled. Nothing deleted." in output
    assert not cloud.deletes


def test_partial_bucket_preview_blocks_recursive_deletion(cloud, owner):
    listing = f"storage ls --all-versions --recursive gs://bucket {cloud.scope}"
    cloud.responses[listing] = "listed-object"
    cloud.diagnostics[listing] = "WARNING: Listing incomplete.\n"
    output = cloud.invoke("gcs-bucket", "gs://bucket", answers=[], code=1)
    assert "listing may be incomplete" in output
    assert not cloud.prompts and not cloud.deletes
