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
        "SUBSCRIPTIONS",
        "projects/demo-project/subscriptions/inbox+1\nprojects/123456789/subscriptions/a.b",
    )
    monkeypatch.setenv(
        "TOPICS",
        "projects/demo-project/topics/orders\nprojects/demo-project/topics/events",
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n' ;;
  "pubsub subscriptions list $SCOPE --format=get(name)") echo "$SUBSCRIPTIONS"; exit "${SUBSCRIPTION_STATUS:-0}" ;;
  "pubsub topics list $SCOPE --format=get(name)") echo "$TOPICS"; exit "${TOPIC_STATUS:-0}" ;;
  "pubsub subscriptions delete "* | "pubsub topics delete "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
""",
    )


def test_pub_sub_previews_both_lists_their_counts_and_the_impact_on_external_subscriptions():
    result = run(*DELETE, "pubsub")
    assert_ordered(
        result.stdout,
        "Pub/Sub subscriptions: 2",
        os.environ["SUBSCRIPTIONS"],
        "Pub/Sub topics: 2",
        os.environ["TOPICS"],
    )
    assert_ordered(result.stdout, "backlog", "other projects", "Dry run")
    assert "[y/N]" not in result.stdout
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_one_confirmation_deletes_subscriptions_before_topics_under_the_displayed_identity():
    output = terminal(*DELETE, "pubsub", "--execute", answers=["y"])
    assert_ordered(
        output, "2 Pub/Sub subscriptions and 2 topics", "demo-project? [y/N]"
    )
    assert (
        deletions()
        == f"pubsub subscriptions delete inbox+1 {os.environ['SCOPE']}\npubsub subscriptions delete a.b {os.environ['SCOPE']}\npubsub topics delete orders {os.environ['SCOPE']}\npubsub topics delete events {os.environ['SCOPE']}".splitlines()
    )


def test_an_empty_list_skips_that_kind_and_two_empty_lists_skip_confirmation():
    terminal(
        *DELETE,
        "pubsub",
        "--execute",
        answers=["y"],
        SUBSCRIPTIONS="",
    )
    assert (
        deletions()
        == f"pubsub topics delete orders {os.environ['SCOPE']}\npubsub topics delete events {os.environ['SCOPE']}".splitlines()
    )
    Path(os.environ["CALLS"]).write_text("")
    output = terminal(
        *DELETE,
        "pubsub",
        "--execute",
        SUBSCRIPTIONS="",
        TOPICS="",
    )
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_partial_results_and_invalid_names_in_either_list_block_the_entire_batch():
    terminal(
        *DELETE,
        "pubsub",
        "--execute",
        answers=["y"],
        code=3,
        SUBSCRIPTION_STATUS="3",
    )
    output = terminal(
        *DELETE,
        "pubsub",
        "--execute",
        answers=["y"],
        code=4,
        TOPIC_STATUS="4",
    )
    for invalid in [
        "projects/other-project/topics/orders",
        "projects/123456780/topics/orders",
        "projects/demo-project/subscriptions/orders",
        "projects/demo-project/topics/orders/extra",
        "projects/demo-project/topics/--quiet",
    ]:
        output = terminal(
            *DELETE,
            "pubsub",
            "--execute",
            answers=["y"],
            code=1,
            TOPICS=os.environ["TOPICS"] + "\n" + invalid,
        )
        assert "[y/N]" not in output
    terminal(
        *DELETE,
        "pubsub",
        "--execute",
        answers=["y"],
        code=1,
        SUBSCRIPTIONS="projects/demo-project/topics/orders",
    )
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_failed_subscription_deletion_stops_before_any_other_subscription_or_topic():
    terminal(
        *DELETE,
        "pubsub",
        "--execute",
        answers=["y"],
        code=7,
        DELETE_STATUS="7",
    )
    assert deletions() == [f"pubsub subscriptions delete inbox+1 {os.environ['SCOPE']}"]
