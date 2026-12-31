import os
import re
import signal
import subprocess
from pathlib import Path

import pytest

from gcp_cli import streaming

from ..support import run, stub, workflow


def subscription():
    return Path(os.environ["CALLS"]).read_text().split()[1]


trigger_run = workflow("streaming.build", "demo-project", "us-central1", "deploy")
listener = workflow("streaming.listen", "projects/example/topics/events")


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud-config")
    monkeypatch.setenv("STUB_LOCATION", "us-central1")
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
set -eu
case "$*" in
  "builds triggers run deploy --project=demo-project --region=us-central1 "*)
    printf '%s\n' "$@" >"$CALLS"
    echo "${BUILD_ID-build-1}"
    exit "${RUN_EXIT:-0}" ;;
  "beta builds log build-1 --project=demo-project --region=us-central1 --quiet --stream")
    case "${LOG_MODE:-ok}" in
      error) exit 47 ;;
      stalled) echo stalled; exec sleep 10 >/dev/null 2>&1 3>&- ;;
      ok) echo "streaming logs" ;;
      *) exit 2 ;;
    esac ;;
  "builds describe build-1 --project=demo-project --region=us-central1 --quiet "*) echo "${BUILD_STATUS:-SUCCESS}" ;;
  "--project=demo-project pubsub subscriptions create "*" --expiration-period=1d --message-retention-duration=10m") echo "create $5" >"$CALLS"; exit "${CREATE_EXIT:-0}" ;;
  "--project=demo-project pubsub subscriptions pull "*)
    echo "pull $5" >>"$CALLS"
    if [[ -n "${PULL_EXIT:-}" ]]; then exit "$PULL_EXIT"; fi
    if [[ -n "${MESSAGES:-}" && $(grep -c '^pull ' "$CALLS") == 1 ]]; then printf '%s\n' "$MESSAGES"; exit; fi
    kill -TERM "$PPID" ;;
  "--project=demo-project pubsub subscriptions delete "*) echo "delete $5" >>"$CALLS"; exit "${DELETE_EXIT:-0}" ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 2 ;;
esac
""",
    )
    monkeypatch.setenv("STUB_PROJECT", "demo-project")


def test_trigger_run_forwards_the_revision_and_substitutions_streams_logs_and_reports_the_build_result():
    result = run(
        *trigger_run,
        "--branch=feature/one",
        "--substitutions=_MESSAGE=two words,_ENV=dev",
    )
    assert "streaming logs" in result.stdout.splitlines()
    assert "Build succeeded: build-1" in result.stdout.splitlines()
    assert (
        Path(os.environ["CALLS"]).read_text()
        == r"""builds
triggers
run
deploy
--project=demo-project
--region=us-central1
--quiet
--branch=feature/one
--substitutions=_MESSAGE=two words,_ENV=dev
--format=value(metadata.build.id)
"""
    )
    result = run(*trigger_run, code=1, BUILD_STATUS="FAILURE", LOG_MODE="error")
    assert "status=FAILURE" in result.stdout


def test_trigger_run_streams_and_checks_status_in_the_region_of_a_zonal_target(
    monkeypatch,
):
    monkeypatch.setenv("STUB_LOCATION", "us-central1-c")
    result = run(*trigger_run)
    assert "streaming logs" in result.stdout.splitlines()
    assert "Build succeeded: build-1" in result.stdout.splitlines()
    assert "--substitutions" not in Path(os.environ["CALLS"]).read_text()


def test_trigger_run_stops_before_launch_if_the_target_project_or_region_changed_during_selection():
    run(*trigger_run, code=1, STUB_PROJECT="other-project")
    run(*trigger_run, code=1, STUB_LOCATION="global")
    assert not Path(os.environ["CALLS"]).exists()


def test_trigger_run_handles_launch_failures_and_missing_build_ids():
    result = run(*trigger_run, code=7, RUN_EXIT="7")
    assert "Started build" not in result.stdout
    result = run(*trigger_run, code=1, BUILD_ID="")
    assert "no build ID" in result.stdout


def test_trigger_reports_a_successful_build_even_when_its_logs_cannot_be_streamed():
    result = run(*trigger_run, LOG_MODE="error")
    assert "Warning: could not stream" in result.stdout
    assert "Build succeeded: build-1" in result.stdout.splitlines()


@pytest.mark.parametrize(
    ("mode", "status"), [("stalled", "SUCCESS"), ("ok", "WORKING")]
)
def test_trigger_timeout_covers_streaming_and_status_checks(
    monkeypatch, capsys, mode, status
):
    assert streaming.BUILD_TIMEOUT == 3600
    monkeypatch.setattr(streaming, "BUILD_TIMEOUT", 1)
    monkeypatch.setenv("BUILD_STATUS", status)
    monkeypatch.setenv("LOG_MODE", mode)
    with pytest.raises(SystemExit) as error:
        streaming.build("demo-project", "us-central1", "deploy")
    assert error.value.code == 124
    assert (
        "Timed out after 60 minutes waiting for build: build-1"
        in capsys.readouterr().err
    )


def test_ctrl_c_stops_trigger_while_it_streams_the_logs():
    with subprocess.Popen(
        trigger_run,
        env=os.environ | {"LOG_MODE": "stalled"},
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        start_new_session=True,
        text=True,
    ) as process:
        try:
            assert process.stdout
            for line in process.stdout:
                if line.strip() == "stalled":
                    break
            else:
                pytest.fail("stream ended before the interrupt")
            os.killpg(process.pid, signal.SIGINT)
            assert process.wait(timeout=5) in (-signal.SIGINT, 130)
        finally:
            if process.poll() is None:
                os.killpg(process.pid, signal.SIGKILL)


def test_a_stopped_listener_deletes_its_subscription_once():
    run(*listener, code=143)
    name = subscription()
    assert re.search("^listen-events-[a-f0-9]{32}$", name)
    assert (
        Path(os.environ["CALLS"]).read_text()
        == f"create {name}\npull {name}\ndelete {name}" + "\n"
    )


def test_a_listener_prints_each_message_as_it_was_published_and_polls_again(
    monkeypatch,
):
    monkeypatch.setenv(
        "MESSAGES", '{"id":1}\nabcd\n日本語\n  first line \\n\nsecond line'
    )
    result = run(*listener, code=143)
    assert result.stdout == os.environ["MESSAGES"]
    assert (
        len(re.findall("^pull ", Path(os.environ["CALLS"]).read_text(), re.MULTILINE))
        == 2
    )


def test_each_listener_creates_its_own_subscription():
    run(*listener, code=143)
    first = subscription()
    run(*listener, code=143)
    assert subscription() != first


def test_a_listener_keeps_the_exit_code_of_a_failed_pull_and_warns_when_it_cannot_delete_the_subscription():
    result = run(*listener, code=7, PULL_EXIT="7", DELETE_EXIT="1")
    assert (
        f"Warning: could not delete subscription {subscription()}"
        in result.stdout.splitlines()
    )


def test_a_listener_never_deletes_a_subscription_that_it_failed_to_create():
    run(*listener, code=3, CREATE_EXIT="3")
    assert re.search(
        "^create listen-events-[a-f0-9]{32}$",
        Path(os.environ["CALLS"]).read_text().rstrip("\n"),
    )
