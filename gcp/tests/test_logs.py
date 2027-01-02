import json
import os
import select
import subprocess
import sys
from urllib.parse import unquote

import pytest

from gcp_cli import compose, fzf
from gcp_cli.commands import logs

READ = ("gcloud", "logging", "read")
RUN = {
    "logName": "projects/demo/logs/stdout",
    "insertId": "id1",
    "timestamp": "2026-12-31T15:00:00Z",
    "resource": {"type": "cloud_run_revision", "labels": {"service_name": "api"}},
    "severity": "ERROR",
    "jsonPayload": {"message": "失敗\n\033[2J"},
}
SQL = {
    "resource": {"type": "cloudsql_database", "labels": {"database_id": "demo:db"}},
    "textPayload": "down",
}


@pytest.fixture(autouse=True)
def project(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo")
    fake_cloud.reply(*READ, stdout=json.dumps([RUN, SQL]))


def test_history_search(gcp, fake_cloud, capsys, monkeypatch):
    monkeypatch.setattr(logs.time, "time", lambda: 1767225600)
    text = '失敗" OR "x'
    assert (
        gcp("logs", text, "--since", "30m", "--error", "--run", "api", "--trace", "t1")
        == 0
    )
    assert fake_cloud.calls[-1] == (
        *READ,
        'timestamp>="2025-12-31T23:30:00+00:00" AND timestamp<"2026-01-01T00:00:00+00:00" AND severity>=ERROR AND resource.type="cloud_run_revision" AND resource.labels.service_name="api" AND trace:"t1" AND '
        + json.dumps(text, ensure_ascii=False),
        "--project=demo",
        "--format=json",
        "--quiet",
        "--order=desc",
        "--limit=1000",
    )
    assert capsys.readouterr().out.splitlines() == [
        "2027-01-01 00:00:00  ERROR  Cloud Run  api  失敗  [2J",
        "-  DEFAULT  Cloud SQL  demo:db  down",
    ]


def test_browse(gcp, monkeypatch, capsys, fake_cloud):
    pages = []

    def choose(rows, *options):
        pages.append((rows, options))
        return "1" if len(pages) < 3 else "0"

    monkeypatch.setattr(fzf, "fzf", choose)
    other = RUN | {
        "resource": {
            "type": "cloud_run_revision",
            "labels": {"service_name": "worker"},
        },
        "jsonPayload": {"message": "other"},
    }
    fake_cloud.reply(*READ, stdout=json.dumps([RUN, other, SQL]))
    assert gcp("logs", tty=True) == 0
    assert "Cloud Run (2)" in pages[0][0] and "Cloud SQL (1)" in pages[0][0]
    assert "api (1)" in pages[1][0] and "demo:db" not in pages[1][0]
    assert "--ansi" in pages[2][1] and "--no-sort" in pages[2][1]
    assert "\033[31mERROR" in pages[2][0] and "other" not in pages[2][0]
    detail, url = capsys.readouterr().out.split("\nLogs Explorer\n")
    assert json.loads(detail) == RUN
    assert 'insertId="id1"?project=demo' in unquote(url)


@pytest.mark.parametrize(
    "args", ["--since 0m", "-f --since 1h", "--run api --gke app", "--trace="]
)
def test_invalid(gcp, fake_cloud, args):
    assert gcp("logs", *args.split()) == 2
    assert not fake_cloud.calls


def test_empty_and_error(gcp, fake_cloud, capsys):
    fake_cloud.reply(*READ, stdout="[]")
    assert gcp("logs", tty=True) == 0
    assert "No matching logs in demo" in capsys.readouterr().err
    fake_cloud.reply(*READ, code=7)
    assert gcp("logs") == 7


def test_stream_does_not_wait_for_separator_or_eof():
    entry = json.dumps(RUN, ensure_ascii=False).encode()
    stream = logs.stream_entries(
        iter(bytes([byte]) for byte in b"[\n  " + entry + b",\n" + entry + b"]")
    )
    assert list(stream) == [RUN, RUN]

    def live():
        yield b"[\n" + entry
        pytest.fail("read past the complete entry")

    assert next(logs.stream_entries(live())) == RUN


@pytest.mark.parametrize("code", [0, 8])
def test_tail(gcp, monkeypatch, capsys, code):
    entry = {
        "timestamp": RUN["timestamp"],
        "severity": 500,
        "resource": {"type": "k8s_container", "labels": {"container_name": "worker"}},
        "json_payload": {"message": "timeout"},
    }

    def launch(*args, **options):
        assert args == (
            "env",
            "PYTHONUNBUFFERED=1",
            "gcloud",
            "beta",
            "logging",
            "tail",
            'severity>=ERROR AND resource.type="k8s_container" AND resource.labels.container_name="worker" AND trace:"t1" AND "timeout"',
            "--project=demo",
            "--format=json",
            "--quiet",
        )
        return subprocess.Popen(
            [
                sys.executable,
                "-c",
                f"print({json.dumps([entry], indent=2)!r}); raise SystemExit({code})",
            ],
            text=True,
            **options,
        )

    monkeypatch.setattr(compose, "popen", launch)
    assert (
        gcp("logs", "-f", "--gke", "worker", "--error", "--trace", "t1", "timeout")
        == code
    )
    assert (
        capsys.readouterr().out == "2027-01-01 00:00:00  ERROR  GKE  worker  timeout\n"
    )


@pytest.mark.parametrize(
    ("failure", "code"), [(KeyboardInterrupt, 130), (BrokenPipeError, 1)]
)
def test_follow_stops_the_whole_client(gcp, monkeypatch, failure, code):
    reader, writer = os.pipe()
    client = (
        "import subprocess, sys, time\n"
        "subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'], "
        f"pass_fds=[{writer}])\n"
        f"print({json.dumps([RUN])!r}, flush=True)\n"
        "time.sleep(30)"
    )
    launch = subprocess.Popen

    def popen(*args, **options):
        process = launch(
            [sys.executable, "-c", client], text=True, pass_fds=[writer], **options
        )
        os.close(writer)
        return process

    rows = []

    def stop(*args):
        rows.append(args)
        raise failure

    monkeypatch.setattr(compose, "popen", popen)
    monkeypatch.setattr(logs, "line", stop)
    assert gcp("logs", "-f") == code
    assert rows
    assert select.select([reader], [], [], 5)[0]
    os.close(reader)


def test_tail_audit_entry_shows_the_method(gcp, monkeypatch, capsys):
    entry = {
        "timestamp": RUN["timestamp"],
        "severity": 500,
        "resource": RUN["resource"],
        "proto_payload": {"method_name": "google.cloud.run.v2.Services.UpdateService"},
    }
    launch = subprocess.Popen

    def popen(*args, **options):
        script = f"print({json.dumps([entry])!r})"
        return launch([sys.executable, "-c", script], text=True, **options)

    monkeypatch.setattr(compose, "popen", popen)
    assert gcp("logs", "-f") == 0
    assert capsys.readouterr().out == (
        "2027-01-01 00:00:00  ERROR  Cloud Run  api  "
        "google.cloud.run.v2.Services.UpdateService\n"
    )
