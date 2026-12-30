import os
import subprocess
import sys
from subprocess import CompletedProcess
from unittest.mock import Mock

import pytest

from gcp_cli.workers import build

RUN = ("run", "deploy", "--project=demo-project", "--region=us-central1", "--quiet")
TRIGGER = ("build-trigger", "example")
STARTED = CompletedProcess([], 0, "build-1\n")
STREAM = CompletedProcess([], 0)
SUCCESS = CompletedProcess([], 0, "SUCCESS\n")


@pytest.fixture(autouse=True)
def region(monkeypatch):
    monkeypatch.setenv("DEFAULT_LOCATION", "us-central1")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "demo-project")


@pytest.mark.parametrize(
    "args,expected",
    [
        (TRIGGER, ["example", "--region", "us-central1"]),
        (
            (*TRIGGER, "_ENV=dev,_MESSAGE=two words"),
            ["example", "--region", "us-central1", "--substitutions=_ENV=dev,_MESSAGE=two words"],
        ),
        (
            (*RUN, "--branch=feature/one", "--substitutions=_MESSAGE=two words,_ENV=dev"),
            [*RUN[1:], "--branch=feature/one", "--substitutions=_MESSAGE=two words,_ENV=dev"],
        ),
    ],
)
def test_forwards_exact_arguments_streams_and_waits(commands, capsys, args, expected):
    commands.side_effect = [STARTED, STREAM, SUCCESS]
    build.trigger(*args)
    launch, stream, describe = commands.call_args_list
    assert launch.args[0] == [
        "gcloud",
        "builds",
        "triggers",
        "run",
        *expected,
        "--format=value(metadata.build.id)",
    ]
    assert stream.args[0] == [
        "gcloud",
        "beta",
        "builds",
        "log",
        "build-1",
        "--region",
        "us-central1",
        "--stream",
    ]
    assert "stdout" not in stream.kwargs
    assert describe.args[0] == [
        "gcloud",
        "builds",
        "describe",
        "build-1",
        "--region",
        "us-central1",
        "--format=value(status)",
    ]
    assert capsys.readouterr().out.splitlines() == [
        "Started build: build-1",
        "Build succeeded: build-1",
    ]


@pytest.mark.parametrize(
    "key,value",
    [
        ("CLOUDSDK_CORE_PROJECT", "other-project"),
        ("DEFAULT_LOCATION", "global"),
        ("DEFAULT_LOCATION", ""),
    ],
)
def test_stops_before_launch_if_project_or_region_changed(commands, monkeypatch, key, value):
    monkeypatch.setenv(key, value)
    with pytest.raises(SystemExit):
        build.trigger(*RUN)
    commands.assert_not_called()


@pytest.mark.parametrize(
    "result,code",
    [
        (CompletedProcess([], 7), 7),
        (CompletedProcess([], 0, ""), "Cloud Build returned no build ID."),
    ],
)
def test_launch_failure_or_missing_id_stops_before_stream(commands, result, code):
    commands.return_value = result
    with pytest.raises(SystemExit) as stopped:
        build.trigger(*RUN)
    assert stopped.value.code == code
    commands.assert_called_once()


def test_stream_failure_still_polls_until_final_status(commands, monkeypatch, capsys):
    commands.side_effect = [
        STARTED,
        CompletedProcess([], 47),
        CompletedProcess([], 0, "WORKING"),
        SUCCESS,
    ]
    sleep = Mock()
    monkeypatch.setattr(build.time, "sleep", sleep)
    build.trigger(*TRIGGER)
    sleep.assert_called_once_with(10)
    output = capsys.readouterr()
    assert "Warning: could not stream" in output.err
    assert "Build succeeded: build-1" in output.out


@pytest.mark.parametrize("args", [TRIGGER, RUN])
@pytest.mark.parametrize(
    "result,message",
    [
        (CompletedProcess([], 0, "FAILURE"), "status=FAILURE"),
        (CompletedProcess([], 1), "Could not get the status"),
    ],
)
def test_failed_build_or_status_request(commands, args, result, message):
    commands.side_effect = [STARTED, STREAM, result]
    with pytest.raises(SystemExit, match=message):
        build.trigger(*args)


@pytest.mark.parametrize("args,code", [(TRIGGER, 1), (RUN, 124)])
@pytest.mark.parametrize("stalled", ["stream", "poll"])
def test_stream_and_polling_share_one_hour_deadline(
    commands, monkeypatch, capsys, args, code, stalled
):
    clock = Mock()
    clock.monotonic.side_effect = [0, 3598, 3599, 3600]
    monkeypatch.setattr(build, "time", clock)
    if stalled == "stream":
        commands.side_effect = [STARTED, subprocess.TimeoutExpired("log", 3600)]
    else:
        commands.side_effect = [STARTED, STREAM, CompletedProcess([], 0, "WORKING")]
    with pytest.raises(SystemExit) as stopped:
        build.trigger(*args)
    assert stopped.value.code == code
    assert commands.call_args_list[1].kwargs["timeout"] == 3600
    if stalled == "poll":
        assert commands.call_args.kwargs["timeout"] == 2
        clock.sleep.assert_called_once_with(1)
    assert "Timed out after 60 minutes waiting for build: build-1" in capsys.readouterr().err


def test_interrupt_stops_stream(tmp_path, monkeypatch):
    stub = tmp_path / "gcloud"
    stub.write_text(
        f"#!{sys.executable}\n"
        + """
import os, signal, sys
if sys.argv[1:4] == ["builds", "triggers", "run"]:
    print("build-1")
elif sys.argv[1:4] == ["beta", "builds", "log"]:
    print("streaming logs", flush=True)
    os.kill(os.getppid(), signal.SIGINT)
else:
    sys.exit(2)
"""
    )
    stub.chmod(0o700)
    monkeypatch.setenv("PATH", f"{tmp_path}:{os.environ['PATH']}")
    result = subprocess.run(
        [sys.executable, build.__file__, *TRIGGER],
        capture_output=True,
        check=False,
        text=True,
        timeout=5,
    )
    assert result.returncode == 130
    assert "streaming logs" in result.stdout
    assert "Traceback" not in result.stderr
