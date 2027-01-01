import re
import signal
import subprocess
import sys

import pytest

from gcp_cli import compose, streaming
from gcp_cli.commands import pubsub
from gcp_cli.commands import trigger as trigger_command
from gcp_cli.runner import handle_errors

from .fake import Reply

SCOPE = ("--project=demo-project", "--region=us-central1", "--quiet")
TRIGGER = ("gcloud", "builds", "triggers", "run", "deploy", *SCOPE)
LOG = ("gcloud", "beta", "builds", "log", "build-1", *SCOPE, "--stream")
DESCRIBE = ("gcloud", "builds", "describe", "build-1", *SCOPE)
SUBSCRIPTIONS = ("gcloud", "--project=demo-project", "pubsub", "subscriptions")
TOPIC = "projects/example/topics/events"


class Clock:
    def __init__(self):
        self.now = 0.0

    def monotonic(self):
        return self.now

    def sleep(self, seconds):
        self.now += seconds


def outcome(function, *args):
    try:
        with handle_errors():
            function(*args)
    except SystemExit as error:
        return error.code
    return 0


def trigger(*options):
    return outcome(
        trigger_command.build, "demo-project", "us-central1", "deploy", *options
    )


def listener():
    return outcome(pubsub.listen, TOPIC)


def deliver(number):
    handler = signal.getsignal(number)
    assert callable(handler)
    handler(number, None)


def stalled(args, options):
    if options["timeout"] is None:
        pytest.fail("the log stream has no deadline")
    raise subprocess.TimeoutExpired(args, options["timeout"])


def interrupt(args, options):
    deliver(signal.SIGINT)
    return Reply()


def stop(args, options):
    deliver(signal.SIGTERM)
    return Reply()


def actions(fake_cloud):
    return [
        (call[4], call[5])
        for call in fake_cloud.calls
        if call[: len(SUBSCRIPTIONS)] == SUBSCRIPTIONS
    ]


@pytest.fixture(autouse=True)
def prepare(fake_cloud, monkeypatch):
    clock = Clock()
    for module in (streaming, trigger_command, pubsub):
        monkeypatch.setattr(module, "time", clock)
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", LOCATION="us-central1")
    fake_cloud.reply(*TRIGGER, stdout="build-1\n")
    fake_cloud.reply(*LOG, stdout="streaming logs\n")
    fake_cloud.reply(*DESCRIBE, stdout="SUCCESS\n")
    fake_cloud.reply(*SUBSCRIPTIONS, "create")
    fake_cloud.on(*SUBSCRIPTIONS, "pull", handler=stop)
    fake_cloud.reply(*SUBSCRIPTIONS, "delete")
    return clock


def test_trigger_run_forwards_the_revision_and_substitutions_streams_logs_and_reports_the_build_result(
    fake_cloud, capsys
):
    assert (
        trigger("--branch=feature/one", "--substitutions=_MESSAGE=two words,_ENV=dev")
        == 0
    )
    lines = capsys.readouterr().out.splitlines()
    assert "streaming logs" in lines
    assert "Build succeeded: build-1" in lines
    assert fake_cloud.calls[1] == (
        *TRIGGER,
        "--branch=feature/one",
        "--substitutions=_MESSAGE=two words,_ENV=dev",
        "--format=value(metadata.build.id)",
    )
    fake_cloud.reply(*DESCRIBE, stdout="FAILURE\n")
    fake_cloud.reply(*LOG, code=47)
    assert trigger() == 1
    assert "status=FAILURE" in capsys.readouterr().err


def test_trigger_run_streams_and_checks_status_in_the_region_of_a_zonal_target(
    fake_cloud, capsys
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", LOCATION="us-central1-c")
    assert trigger() == 0
    lines = capsys.readouterr().out.splitlines()
    assert "streaming logs" in lines
    assert "Build succeeded: build-1" in lines
    assert fake_cloud.calls[1:] == [
        (*TRIGGER, "--format=value(metadata.build.id)"),
        LOG,
        (*DESCRIBE, "--format=value(status)"),
    ]


def test_trigger_run_stops_before_launch_if_the_target_project_or_region_changed_during_selection(
    fake_cloud,
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="other-project", LOCATION="us-central1")
    assert trigger() == 1
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", LOCATION="global")
    assert trigger() == 1
    assert not fake_cloud.commands("builds")


def test_trigger_run_handles_launch_failures_and_missing_build_ids(fake_cloud, capsys):
    fake_cloud.reply(*TRIGGER, stdout="build-1\n", code=7)
    assert trigger() == 7
    assert "Started build" not in capsys.readouterr().out
    fake_cloud.reply(*TRIGGER)
    assert trigger() == 1
    assert "no build ID" in capsys.readouterr().err
    assert LOG not in fake_cloud.calls


def test_trigger_reports_a_successful_build_even_when_its_logs_cannot_be_streamed(
    fake_cloud, capsys
):
    fake_cloud.reply(*LOG, code=47)
    assert trigger() == 0
    captured = capsys.readouterr()
    assert "Warning: could not stream" in captured.err
    assert "Build succeeded: build-1" in captured.out.splitlines()


@pytest.mark.parametrize("stream", ["stalled", "working"])
def test_trigger_timeout_covers_streaming_and_status_checks(
    fake_cloud, capsys, prepare, stream
):
    assert trigger_command.BUILD_TIMEOUT == 3600
    if stream == "stalled":
        fake_cloud.on(*LOG, handler=stalled)
    else:
        fake_cloud.reply(*DESCRIBE, stdout="WORKING\n")
    assert trigger() == 124
    assert (
        "Timed out after 60 minutes waiting for build: build-1"
        in capsys.readouterr().err
    )
    assert prepare.now <= 3600
    assert all(
        0 < options["timeout"] <= 3600
        for call, options in zip(fake_cloud.calls, fake_cloud.options, strict=True)
        if call in (LOG, (*DESCRIBE, "--format=value(status)"))
    )


def test_ctrl_c_stops_trigger_while_it_streams_the_logs(fake_cloud):
    fake_cloud.on(*LOG, handler=interrupt)
    assert trigger() == 130
    assert not fake_cloud.commands("describe")


def test_a_stopped_listener_deletes_its_subscription_once(fake_cloud):
    assert listener() == 143
    ((_, name), *_) = actions(fake_cloud)
    assert re.search("^listen-events-[a-f0-9]{32}$", name)
    assert actions(fake_cloud) == [("create", name), ("pull", name), ("delete", name)]
    create, pull, delete = fake_cloud.calls[1:]
    assert create[6:] == (
        "--topic",
        TOPIC,
        "--expiration-period=1d",
        "--message-retention-duration=10m",
    )
    assert pull[6:] == (
        "--auto-ack",
        "--limit=100",
        "--format=value(message.data.decode(base64).decode(utf-8))",
    )
    assert delete[6:] == ("--quiet",)


def test_a_listener_prints_each_message_as_it_was_published_and_polls_again(
    fake_cloud, capsys
):
    messages = '{"id":1}\nabcd\n日本語\n  first line \\n\nsecond line'
    pulls = iter([Reply(messages + "\n")])
    fake_cloud.on(
        *SUBSCRIPTIONS,
        "pull",
        handler=lambda args, options: next(pulls, None) or stop(args, options),
    )
    assert listener() == 143
    assert capsys.readouterr().out == messages + "\n"
    assert [action for action, _ in actions(fake_cloud)].count("pull") == 2


def test_each_listener_creates_its_own_subscription(fake_cloud):
    listener()
    listener()
    first, second = [name for action, name in actions(fake_cloud) if action == "create"]
    assert first != second


def test_a_listener_keeps_the_exit_code_of_a_failed_pull_and_warns_when_it_cannot_delete_the_subscription(
    fake_cloud, capsys
):
    fake_cloud.reply(*SUBSCRIPTIONS, "pull", code=7)
    fake_cloud.reply(*SUBSCRIPTIONS, "delete", code=1)
    assert listener() == 7
    ((_, name), *_) = actions(fake_cloud)
    assert (
        f"Warning: could not delete subscription {name}"
        in capsys.readouterr().err.splitlines()
    )


def test_a_listener_never_deletes_a_subscription_that_it_failed_to_create(
    fake_cloud,
):
    fake_cloud.reply(*SUBSCRIPTIONS, "create", code=3)
    assert listener() == 3
    assert [action for action, _ in actions(fake_cloud)] == ["create"]


def test_a_timed_out_log_stream_terminates_its_child_process(monkeypatch):
    children = []

    def popen(*args, **options):
        sleeper = [sys.executable, "-c", "import time; time.sleep(10)"]
        children.append(subprocess.Popen(sleeper, text=True, **options))
        return children[-1]

    monkeypatch.setattr(compose, "popen", popen)
    monkeypatch.setattr(trigger_command, "BUILD_TIMEOUT", 0.5)
    assert trigger() == 124
    assert [child.returncode for child in children] == [-signal.SIGTERM]
