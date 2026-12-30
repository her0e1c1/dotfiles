import json
import re
import subprocess
import sys

import pytest

from gcp_cli.workers import pubsub

TOPIC = "projects/example/topics/events"


@pytest.fixture
def listen(tmp_path):
    stub = tmp_path / "gcloud"
    stub.write_text(
        f"#!{sys.executable}\n"
        + """
import json, os, signal, sys
from pathlib import Path
assert sys.argv[1:3] == ["pubsub", "subscriptions"]
action = sys.argv[3]
with open("calls", "a") as out:
    print(json.dumps(sys.argv[3:]), file=out)
if action == "pull" and "PULL_EXIT" not in os.environ:
    if "MESSAGES" in os.environ and not Path("sent").exists():
        print(os.environ["MESSAGES"])
        Path("sent").touch()
    else:
        os.kill(os.getppid(), getattr(signal, os.environ.get("STOP_SIGNAL", "SIGTERM")))
sys.exit(int(os.environ.get(action.upper() + "_EXIT", "0")))
"""
    )
    stub.chmod(0o700)
    calls = tmp_path / "calls"

    def invoke(**settings):
        calls.write_text("")
        result = subprocess.run(
            [sys.executable, pubsub.__file__, TOPIC],
            env={"PATH": str(tmp_path), **settings},
            check=False,
            capture_output=True,
            text=True,
            timeout=5,
        )
        return result, [json.loads(line) for line in calls.read_text().splitlines()]

    return invoke


@pytest.mark.parametrize("stop,code", [("SIGTERM", 143), ("SIGINT", 130), ("SIGHUP", 129)])
def test_stopped_listener_deletes_its_subscription_once(listen, stop, code):
    result, calls = listen(STOP_SIGNAL=stop)
    assert result.returncode == code
    name = calls[0][1]
    assert re.fullmatch(r"listen-events-[a-f0-9]{32}", name)
    assert calls == [
        [
            "create",
            name,
            "--topic",
            TOPIC,
            "--expiration-period=1d",
            "--message-retention-duration=10m",
        ],
        [
            "pull",
            name,
            "--auto-ack",
            "--limit=100",
            "--format=value(message.data.decode(base64).decode(utf-8))",
        ],
        ["delete", name, "--quiet"],
    ]


def test_prints_unmodified_messages_and_polls_again(listen):
    messages = '{"id":1}\nabcd\n日本語\n  first line \\n\nsecond line'
    result, calls = listen(MESSAGES=messages)
    assert result.returncode == 143
    assert result.stdout == messages + "\n"
    assert [args[0] for args in calls] == ["create", "pull", "pull", "delete"]


def test_subscription_unique_to_listener(listen):
    _, first = listen()
    _, second = listen()
    assert first[0][1] != second[0][1]


def test_failed_cleanup_preserves_pull_error(listen):
    result, calls = listen(PULL_EXIT="7", DELETE_EXIT="1")
    assert result.returncode == 7
    assert f"Warning: could not delete subscription {calls[0][1]}" in result.stderr


def test_creation_failure_never_deletes(listen):
    result, calls = listen(CREATE_EXIT="3")
    assert result.returncode == 3
    assert [args[0] for args in calls] == ["create"]
