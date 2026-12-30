import os
import pty
import select
import subprocess
import sys

import pytest

BULK = ["artifacts", "pubsub", "secretmanager", "cloudrun"]
ALL = [[name] for name in [*BULK, "project", "default-network"]] + [
    ["gcs-object", "gs://bucket/key"]
]


@pytest.mark.parametrize("args", ALL)
@pytest.mark.parametrize(
    "key,value,error",
    [
        ("DELETE_ENABLED", "OFF", "DELETE_ENABLED=ON"),
        ("GCP_TARGET", "", "No target selected"),
        ("CLOUDSDK_CORE_PROJECT", "123456789", "project ID"),
    ],
)
def test_guard_before_any_request(cloud, monkeypatch, args, key, value, error):
    monkeypatch.setenv(key, value)
    assert error in cloud.invoke(*args, code=1)
    assert error in cloud.invoke(*args, answers=[], code=1)
    assert cloud.calls == []


@pytest.mark.parametrize("args", ALL)
def test_confirmation_cannot_be_piped(cloud, args):
    cloud.tty = False
    assert "interactive terminal" in cloud.invoke(*args, answers=[], code=1)
    assert cloud.calls == []


@pytest.mark.parametrize("args", ALL)
def test_account_is_required(cloud, args):
    cloud.responses[cloud.auth] = ""
    assert "No active account" in cloud.invoke(*args, answers=[], code=1)
    assert cloud.calls == [cloud.auth]


@pytest.mark.parametrize("task", BULK)
def test_bulk_verifies_project_id_and_project_number_before_listing(cloud, task):
    for bad in ["other-project\t123456789", "demo-project\tnot-a-number", "demo-project"]:
        cloud.responses[cloud.project] = bad
        assert "Could not verify" in cloud.invoke(task, answers=[], code=1)
    cloud.failures[cloud.project] = 6
    cloud.invoke(task, answers=[], code=6)
    assert set(cloud.calls) == {cloud.auth, cloud.project}


def test_confirmation_flushes_input_before_each_prompt():
    code = """
from gcp_cli.delete.guard import Scope
Scope('dev', 'demo-project', 'user@example.com', True).confirm('project', require_id=True)
"""
    master, slave = pty.openpty()
    try:
        os.write(master, b"demo-project\ny\n")
        process = subprocess.Popen(
            [sys.executable, "-c", code], stdin=slave, stdout=slave, stderr=slave
        )
        try:
            for expected, answer in [(b"continue: ", b"demo-project\ny\n"), (b"[y/N] ", b"\n")]:
                output = b""
                while expected not in output:
                    assert select.select([master], [], [], 5)[0], output
                    output += os.read(master, 4096)
                os.write(master, answer)
            assert process.wait(timeout=5) == 1
            assert b"Cancelled. Nothing deleted." in os.read(master, 4096)
        finally:
            process.kill()
            process.wait()
    finally:
        os.close(master)
        os.close(slave)
