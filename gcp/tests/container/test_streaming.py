import os
import re
import shutil
import signal
import subprocess
from pathlib import Path

import pytest

from ..support import run, stub


def subscription():
    return Path(os.environ["CALLS"]).read_text().split()[1]


trigger_run = [
    "src/container/cloudbuild.py",
    "deploy",
    "--project=demo-project",
    "--region=us-central1",
    "--quiet",
]
listener = [
    "/usr/bin/timeout",
    "5s",
    "src/container/pubsub.py",
    "projects/example/topics/events",
]


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud-config")
    monkeypatch.setenv("LOCATION", "us-central1")
    monkeypatch.setenv("REAL_TIMEOUT", str(shutil.which("timeout")))
    stub(
        tmp_path / "timeout",
        r"""#!/usr/bin/env bash
set -eu
[[ "$3" == 60m ]]
if [[ ${KILL_TIMEOUT:-} == 1 ]]; then kill -KILL "$$"; fi
exec "$REAL_TIMEOUT" "$1" "$2" 1s "${@:4}"
""",
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
set -eu
case "$*" in
  "builds triggers run deploy --project=demo-project --region=us-central1 "*)
    printf '%s\n' "$@" >"$CALLS"
    echo "${BUILD_ID-build-1}"
    exit "${RUN_EXIT:-0}" ;;
  "beta builds log build-1 --region us-central1 --stream")
    case "${LOG_MODE:-ok}" in
      error) exit 47 ;;
      stalled) echo stalled; exec sleep 10 >/dev/null 2>&1 3>&- ;;
      ok) echo "streaming logs" ;;
      *) exit 2 ;;
    esac ;;
  "builds describe build-1 --region us-central1 "*) echo "${BUILD_STATUS:-SUCCESS}" ;;
  "pubsub subscriptions create "*" --expiration-period=1d --message-retention-duration=10m") echo "create $4" >"$CALLS"; exit "${CREATE_EXIT:-0}" ;;
  "pubsub subscriptions pull "*)
    echo "pull $4" >>"$CALLS"
    if [[ -n "${PULL_EXIT:-}" ]]; then exit "$PULL_EXIT"; fi
    if [[ -n "${MESSAGES:-}" && $(grep -c '^pull ' "$CALLS") == 1 ]]; then printf '%s\n' "$MESSAGES"; exit; fi
    kill "-${STOP_SIGNAL:-TERM}" "$PPID" ;;
  "pubsub subscriptions delete "*) echo "delete $4" >>"$CALLS"; exit "${DELETE_EXIT:-0}" ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 2 ;;
esac
""",
    )
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "demo-project")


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
    monkeypatch.setenv("LOCATION", "us-central1-c")
    result = run(*trigger_run)
    assert "streaming logs" in result.stdout.splitlines()
    assert "Build succeeded: build-1" in result.stdout.splitlines()
    assert "--substitutions" not in Path(os.environ["CALLS"]).read_text()


def test_trigger_run_stops_before_launch_if_the_target_project_or_region_changed_during_selection():
    run(*trigger_run, code=1, CLOUDSDK_CORE_PROJECT="other-project")
    run(*trigger_run, code=1, LOCATION="global")
    assert not Path(os.environ["CALLS"]).exists()


def test_trigger_run_handles_launch_failures_missing_build_ids_and_timeout():
    result = run(*trigger_run, code=7, RUN_EXIT="7")
    assert "Started build" not in result.stdout
    result = run(*trigger_run, code=1, BUILD_ID="")
    assert "no build ID" in result.stdout
    result = run(*trigger_run, code=124, LOG_MODE="stalled")
    assert "Timed out after 60 minutes" in result.stdout


def test_trigger_reports_a_successful_build_even_when_its_logs_cannot_be_streamed():
    result = run(*trigger_run, LOG_MODE="error")
    assert "Warning: could not stream" in result.stdout
    assert "Build succeeded: build-1" in result.stdout.splitlines()


def test_trigger_times_out_when_the_build_does_not_finish():
    result = run(*trigger_run, code=124, BUILD_STATUS="WORKING")
    assert (
        "Timed out after 60 minutes waiting for build: build-1"
        in result.stdout.splitlines()
    )


def test_a_killed_timeout_process_reports_the_timeout_and_exits_137():
    result = run(*trigger_run, code=137, KILL_TIMEOUT="1")
    assert (
        "Timed out after 60 minutes waiting for build: build-1"
        in result.stdout.splitlines()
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


@pytest.mark.parametrize(("stop_signal", "code"), [("TERM", 143), ("INT", 130)])
def test_a_stopped_listener_deletes_its_subscription_once(stop_signal, code):
    run(*listener, code=code, STOP_SIGNAL=stop_signal)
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
