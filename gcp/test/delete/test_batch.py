import pytest

REPOSITORIES = "projects/demo-project/locations/us/repositories/builds\nprojects/123456789/locations/asia-northeast1/repositories/builds"
SUBSCRIPTIONS = "projects/demo-project/subscriptions/inbox+1\nprojects/123456789/subscriptions/a.b"
TOPICS = "projects/demo-project/topics/orders\nprojects/demo-project/topics/events"


@pytest.fixture
def artifacts(cloud):
    listing = f"artifacts repositories list --location=all --verbosity=warning {cloud.scope} --format=get(name)"
    cloud.responses[listing] = REPOSITORIES
    cloud.diagnostics[listing] = "Listing items under project demo-project\n"
    return listing


def test_repositories_preview_then_confirm_for_each_location(cloud, artifacts, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    output = cloud.invoke("artifacts")
    assert f"Artifact Registry repositories: 2\n{REPOSITORIES}" in output
    assert "stored artifacts" in output and "Dry run" in output
    output = cloud.invoke("artifacts", answers=["y"])
    assert "Target: foo-dev   Project: demo-project   Account: user@example.com" in output
    assert "2 Artifact Registry repositories in demo-project? [y/N]" in output
    assert cloud.deletes == [
        f"artifacts repositories delete builds --location={location} {cloud.scope}"
        for location in ["us", "asia-northeast1"]
    ]


def test_invalid_or_failed_repository_list_closes_batch(cloud, artifacts):
    cloud.failures[artifacts] = 3
    assert "Listing items" in cloud.invoke("artifacts", answers=[], code=3)
    cloud.failures.clear()
    cloud.diagnostics[artifacts] += "WARNING: Failed to list repositories\n"
    assert "Failed to list repositories" in cloud.invoke("artifacts", answers=[], code=1)
    cloud.diagnostics.clear()
    for invalid in [
        "projects/other-project/locations/us/repositories/builds",
        "projects/demo-project/locations//repositories/builds",
        "projects/demo-project/locations/--quiet/repositories/builds",
        "projects/demo-project/locations/us/packages/builds",
        "projects/demo-project/locations/us/repositories/builds/extra",
    ]:
        cloud.responses[artifacts] = f"{REPOSITORIES}\n{invalid}"
        cloud.invoke("artifacts", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes


def test_no_repositories_skips_confirmation(cloud, artifacts):
    cloud.responses[artifacts] = ""
    assert "repositories: 0" in cloud.invoke("artifacts", answers=[])
    assert not cloud.prompts and not cloud.deletes


def test_failed_repository_stops_before_next_location(cloud, artifacts):
    first = f"artifacts repositories delete builds --location=us {cloud.scope}"
    cloud.failures[first] = 7
    cloud.invoke("artifacts", answers=["y"], code=7)
    assert cloud.deletes == [first]


@pytest.fixture
def pubsub(cloud):
    listings = {
        kind: f"pubsub {kind} list {cloud.scope} --format=get(name)"
        for kind in ["subscriptions", "topics"]
    }
    cloud.responses[listings["subscriptions"]] = SUBSCRIPTIONS
    cloud.responses[listings["topics"]] = TOPICS
    return listings


@pytest.mark.parametrize("has_subscriptions", [True, False])
def test_subscriptions_deleted_before_topics(cloud, pubsub, has_subscriptions):
    expected = []
    if has_subscriptions:
        expected.extend(
            f"pubsub subscriptions delete {name} {cloud.scope}" for name in ["inbox+1", "a.b"]
        )
    else:
        cloud.responses[pubsub["subscriptions"]] = ""
    expected.extend(f"pubsub topics delete {name} {cloud.scope}" for name in ["orders", "events"])
    output = cloud.invoke("pubsub")
    if has_subscriptions:
        assert f"Pub/Sub subscriptions: 2\n{SUBSCRIPTIONS}" in output
    assert f"Pub/Sub topics: 2\n{TOPICS}" in output
    assert "backlog" in output and "other projects" in output and "Dry run" in output
    output = cloud.invoke("pubsub", answers=["y"])
    assert (
        f"{len(expected) - 2} Pub/Sub subscriptions and 2 topics in demo-project? [y/N]" in output
    )
    assert cloud.deletes == expected


def test_no_subscriptions_or_topics_avoids_confirmation(cloud, pubsub):
    for listing in pubsub.values():
        cloud.responses[listing] = ""
    cloud.invoke("pubsub", answers=[])
    assert not cloud.prompts and not cloud.deletes


def test_failed_or_invalid_pubsub_listing_blocks_entire_batch(cloud, pubsub):
    for listing in pubsub.values():
        cloud.failures[listing] = 3
        cloud.invoke("pubsub", answers=[], code=3)
        cloud.failures.clear()
    for invalid in [
        "projects/other-project/topics/orders",
        "projects/123456780/topics/orders",
        "projects/demo-project/subscriptions/orders",
        "projects/demo-project/topics/orders/extra",
        "projects/demo-project/topics/--quiet",
    ]:
        cloud.responses[pubsub["topics"]] = f"{TOPICS}\n{invalid}"
        cloud.invoke("pubsub", answers=[], code=1)
    cloud.responses[pubsub["topics"]] = TOPICS
    cloud.responses[pubsub["subscriptions"]] = TOPICS
    cloud.invoke("pubsub", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes


def test_failed_subscription_stops_before_anything_else(cloud, pubsub):
    first = f"pubsub subscriptions delete inbox+1 {cloud.scope}"
    cloud.failures[first] = 7
    cloud.invoke("pubsub", answers=["y"], code=7)
    assert cloud.deletes == [first]


@pytest.fixture
def secretmanager(cloud):
    commands = {"locations": f"secrets locations list {cloud.scope} --format=get(locationId)"}
    cloud.responses[commands["locations"]] = "global\nus\neurope-north1\nus-central1"
    for location in ["ca", "eu", "global", "in", "us", "us-central1"]:
        flag = f" --location={location}" if location != "global" else ""
        commands[location] = f"secrets list {cloud.scope}{flag} --format=get(name,etag)"
        cloud.responses[commands[location]] = ""
    cloud.responses[commands["eu"]] = 'projects/123456789/locations/eu/secrets/--flag\t"eu-etag"'
    cloud.responses[commands["global"]] = 'projects/123456789/secrets/api-key\t"global-etag"'
    cloud.responses[commands["us-central1"]] = (
        'projects/demo-project/locations/us-central1/secrets/api-key\t"regional-etag"'
    )
    return commands


def test_secretmanager_preview_uses_each_endpoint_once_and_hides_etags(
    cloud, secretmanager, monkeypatch
):
    monkeypatch.setenv("GCP_TARGET", "prod")
    output = cloud.invoke("secretmanager")
    assert "Target: prod   Project: demo-project   Account: user@example.com" in output
    assert "Secret Manager secrets: 3" in output
    for name in [
        "locations/eu/secrets/--flag",
        "projects/123456789/secrets/api-key",
        "locations/us-central1/secrets/api-key",
    ]:
        assert name in output
    assert "all of its versions" in output and "Dry run" in output and "etag" not in output
    assert [call for call in cloud.calls if call.startswith("secrets ")] == list(
        secretmanager.values()
    )


@pytest.mark.parametrize("code", [0, 7])
def test_secretmanager_passes_etags_and_preserves_flag_like_names(cloud, secretmanager, code):
    expected = [
        f'secrets delete {cloud.scope} --location=eu --etag="eu-etag" -- --flag',
        f'secrets delete {cloud.scope} --etag="global-etag" -- api-key',
        f'secrets delete {cloud.scope} --location=us-central1 --etag="regional-etag" -- api-key',
    ]
    cloud.failures[expected[0]] = code
    output = cloud.invoke("secretmanager", answers=["Y"], code=code)
    assert "will not be restored" in output
    assert cloud.prompts == [
        "Delete 3 Secret Manager secrets and all their versions in demo-project? [y/N] "
    ]
    assert cloud.deletes == (expected[:1] if code else expected)


def test_no_secrets_skips_confirmation(cloud, secretmanager):
    for key in ["eu", "global", "us-central1"]:
        cloud.responses[secretmanager[key]] = ""
    assert "Nothing to delete" in cloud.invoke("secretmanager", answers=[])
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize("key", ["locations", "us-central1"])
def test_failed_secret_listing_stops_entire_batch(cloud, secretmanager, key):
    cloud.failures[secretmanager[key]] = 4
    cloud.invoke("secretmanager", answers=[], code=4)
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize(
    "key,value",
    [
        ("locations", ""),
        ("locations", "a.example.com"),
        ("global", "projects/987654321/secrets/api-key\ttag"),
        ("global", "projects/other-project/secrets/api-key\ttag"),
        ("global", "projects/demo-project/locations/us-central1/secrets/api-key\ttag"),
        ("global", "projects/demo-project/secrets/api-key/versions/1\ttag"),
        ("us-central1", "projects/123456789/secrets/api-key\ttag"),
        ("us-central1", "projects/demo-project/locations/us-central1/secrets/api-key"),
    ],
)
def test_invalid_location_name_or_missing_etag_blocks_batch(cloud, secretmanager, key, value):
    cloud.responses[secretmanager[key]] = value
    output = cloud.invoke("secretmanager", answers=[], code=1)
    if key == "us-central1" and "\t" not in value:
        assert "ETag" in output
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize("answer", ["", "n", " y", "yes", "demo-project"])
def test_batch_confirmation_requires_single_y(cloud, secretmanager, answer):
    output = cloud.invoke("secretmanager", answers=[answer], code=1)
    assert "Cancelled. Nothing deleted." in output
    assert not cloud.deletes


@pytest.mark.parametrize("task", ["pubsub", "secretmanager"])
def test_partial_listing_blocks_confirmation(cloud, secretmanager, pubsub, task):
    command = pubsub["topics"] if task == "pubsub" else secretmanager["us-central1"]
    cloud.diagnostics[command] = "WARNING: Some results unavailable.\n"
    output = cloud.invoke(task, answers=[], code=1)
    assert "listing may be incomplete" in output
    assert not cloud.prompts and not cloud.deletes
