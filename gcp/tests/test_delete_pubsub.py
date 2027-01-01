import sys

import pytest

from gcp_cli import cli
from gcp_cli.delete import guard
from gcp_cli.runner import handle_errors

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
SUBSCRIPTIONS = (
    "projects/demo-project/subscriptions/inbox+1",
    "projects/123456789/subscriptions/a.b",
)
TOPICS = (
    "projects/demo-project/topics/orders",
    "projects/demo-project/topics/events",
)


def listing(kind):
    return ("gcloud", "pubsub", kind, "list", *SCOPE, "--format=get(name)")


def deletion(kind, name):
    return ("gcloud", "pubsub", kind, "delete", name, *SCOPE)


@pytest.fixture(autouse=True)
def prepare(fake_cloud, tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("PWD", str(tmp_path))
    monkeypatch.setenv("DOCKER_CLI_HINTS", "false")
    monkeypatch.setattr(cli.app, "registered_groups", list(cli.app.registered_groups))
    monkeypatch.setattr(cli, "delete_enabled", lambda: True)
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(*DESCRIBE, stdout="demo-project\t123456789\n")
    fake_cloud.reply(*listing("subscriptions"), stdout="\n".join(SUBSCRIPTIONS))
    fake_cloud.reply(*listing("topics"), stdout="\n".join(TOPICS))
    fake_cloud.reply("gcloud", "pubsub", "subscriptions", "delete")
    fake_cloud.reply("gcloud", "pubsub", "topics", "delete")


@pytest.fixture
def prompts(monkeypatch):
    asked = []

    def ask(prompt):
        asked.append(prompt)
        return b"y\n"

    monkeypatch.setattr(guard, "ask", ask)
    return asked


@pytest.fixture
def gcp(monkeypatch):
    def run(*args):
        monkeypatch.setattr(sys, "argv", ["gcp", *args])
        for stream in (sys.stdin, sys.stdout):
            monkeypatch.setattr(stream, "isatty", lambda: True)
        with pytest.raises(SystemExit) as error, handle_errors():
            cli.main()
        return error.value.code or 0

    return run


def test_pub_sub_previews_both_lists_their_counts_and_the_impact_on_external_subscriptions(
    fake_cloud, gcp, prompts, capsys
):
    assert gcp("delete", "pubsub") == 0
    assert_ordered(
        capsys.readouterr().out,
        "Pub/Sub subscriptions: 2",
        *SUBSCRIPTIONS,
        "Pub/Sub topics: 2",
        *TOPICS,
        "backlog",
        "other projects",
        "Dry run",
    )
    assert not prompts
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        AUTH,
        DESCRIBE,
        listing("subscriptions"),
        listing("topics"),
    ]


def test_one_confirmation_deletes_subscriptions_before_topics_under_the_displayed_identity(
    fake_cloud, gcp, prompts
):
    assert gcp("delete", "pubsub", "--execute") == 0
    (prompt,) = prompts
    assert_ordered(
        prompt, "2 Pub/Sub subscriptions and 2 topics", "demo-project? [y/N]"
    )
    assert fake_cloud.commands("delete") == [
        deletion("subscriptions", "inbox+1"),
        deletion("subscriptions", "a.b"),
        deletion("topics", "orders"),
        deletion("topics", "events"),
    ]


def test_an_empty_list_skips_that_kind(fake_cloud, gcp, prompts):
    fake_cloud.reply(*listing("subscriptions"))
    assert gcp("delete", "pubsub", "--execute") == 0
    assert fake_cloud.commands("delete") == [
        deletion("topics", "orders"),
        deletion("topics", "events"),
    ]


def test_two_empty_lists_skip_confirmation(fake_cloud, gcp, prompts):
    fake_cloud.reply(*listing("subscriptions"))
    fake_cloud.reply(*listing("topics"))
    assert gcp("delete", "pubsub", "--execute") == 0
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(("kind", "code"), (("subscriptions", 3), ("topics", 4)))
def test_a_partial_result_from_either_list_blocks_the_entire_batch(
    fake_cloud, gcp, prompts, kind, code
):
    fake_cloud.reply(*listing(kind), stdout="\n".join(TOPICS), code=code)
    assert gcp("delete", "pubsub", "--execute") == code
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(
    ("kind", "name"),
    (
        ("topics", "projects/other-project/topics/orders"),
        ("topics", "projects/123456780/topics/orders"),
        ("topics", "projects/demo-project/subscriptions/orders"),
        ("topics", "projects/demo-project/topics/orders/extra"),
        ("topics", "projects/demo-project/topics/--quiet"),
        ("subscriptions", "projects/demo-project/topics/orders"),
    ),
)
def test_an_invalid_name_in_either_list_blocks_the_entire_batch(
    fake_cloud, gcp, prompts, kind, name
):
    fake_cloud.reply(*listing(kind), stdout=name)
    assert gcp("delete", "pubsub", "--execute") == 1
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_failed_subscription_deletion_stops_before_any_other_subscription_or_topic(
    fake_cloud, gcp, prompts
):
    fake_cloud.reply("gcloud", "pubsub", "subscriptions", "delete", code=7)
    assert gcp("delete", "pubsub", "--execute") == 7
    assert fake_cloud.commands("delete") == [deletion("subscriptions", "inbox+1")]
