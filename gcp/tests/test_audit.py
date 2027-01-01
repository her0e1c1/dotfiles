import json
import re
import subprocess
from datetime import datetime, timedelta

import pytest

from gcp_cli.commands import audit

from .fake import Reply
from .support import assert_ordered

OPTIONS = ["--wrap", r"--delimiter=\t", "--with-nth=2..", "--accept-nth=1"]


class Picker:
    def __init__(self):
        self.answers = []
        self.headers = []
        self.rows = []

    def __call__(self, rows, *options):
        assert list(options[:4]) == OPTIONS
        match = self.answers[len(self.rows)]
        self.headers.append(" ".join(options))
        self.rows.append(rows)
        if match == "cancel":
            raise subprocess.CalledProcessError(130, ["fzf"])
        if match == "more":
            assert "ctrl-l:become(echo more)" in options
            return "more"
        for line in rows.splitlines():
            index, label = line.split("\t")
            if match in label:
                return index
        raise subprocess.CalledProcessError(1, ["fzf"])


def entry(
    actor,
    service="run.googleapis.com",
    location="asia-northeast1",
    method="google.cloud.run.v1.Services.DeleteService",
    code=0,
):
    return {
        "timestamp": "2026-12-30T03:30:00Z",
        "insertId": "selected",
        "resource": {"labels": {"location": location}},
        "protoPayload": {
            "serviceName": service,
            "resourceName": "namespaces/p/services/api",
            "methodName": method,
            "status": {"code": code},
            "authenticationInfo": {
                "principalEmail": actor,
                "serviceAccountDelegationInfo": [
                    {"principalEmail": "alice@example.com"}
                ],
                "serviceDelegationHistory": {
                    "originalPrincipal": "user:bob@example.com"
                },
            },
        },
    }


ENTRIES = [
    entry("other@example.com", service="other.example.com"),
    entry("west@example.com", location="us-west1"),
    entry("deploy@example.com"),
    entry("older@example.com", method="ReplaceService", code=7),
]
FIRST_PAGE = ENTRIES[:2] + [{}] * 999


@pytest.fixture
def picker(monkeypatch):
    fake = Picker()
    monkeypatch.setattr(audit, "fzf", fake)
    return fake


@pytest.fixture
def logs(fake_cloud, write_target, monkeypatch, picker):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(GOOGLE_CLOUD_PROJECT="sample-project")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="sample-project")
    pages = {}

    def read(args, options):
        return Reply(json.dumps(pages.get(args[6], ENTRIES)))

    fake_cloud.on("gcloud", "logging", "read", handler=read)
    return pages


def reads(fake_cloud):
    return fake_cloud.commands("logging")


def test_audit_chooses_an_exact_resource_and_location_from_logged_changes_and_keeps_the_selected_actor_and_link(
    fake_cloud, gcp, logs, picker, capsys
):
    picker.answers = ["Cloud Run", "api  asia-northeast1", "DeleteService", "deploy"]
    assert gcp("audit") == 0
    (read,) = reads(fake_cloud)
    assert read[6] == "--limit=1001"
    headers = "\n".join(picker.headers)
    assert "sample-project" in headers
    assert len(re.findall("asia-northeast1", headers)) == 2
    assert "Cloud Run  run.googleapis.com (3)" in picker.rows[0]
    assert "other.example.com (1)" in picker.rows[0]
    assert "api  us-west1" in picker.rows[1]
    assert "api  asia-northeast1  namespaces/p/services/api (2)" in picker.rows[1]
    assert "ReplaceService (1)" in picker.rows[2]
    assert len(picker.rows[3].splitlines()) == 1
    assert "deploy@example.com" in picker.rows[3]
    assert (
        capsys.readouterr().out
        == r"""Project       sample-project
Time          2026-12-30 12:30:00 JST
Service       run.googleapis.com
Operation     google.cloud.run.v1.Services.DeleteService
Resource      namespaces/p/services/api
Location      asia-northeast1
Actor         deploy@example.com
Delegated by  alice@example.com
Initiated by  user:bob@example.com
Result        OK

Logs Explorer
https://console.cloud.google.com/logs/query;query=logName%3D%22projects%2Fsample-project%2Flogs%2Fcloudaudit.googleapis.com%252Factivity%22%0Atimestamp%3D%222026-12-30T03%3A30%3A00Z%22%0AinsertId%3D%22selected%22?project=sample-project
"""
    )


def test_audit_shows_all_matching_changes_in_server_order_and_loads_more_in_the_same_time_window(
    fake_cloud, gcp, logs, picker, capsys
):
    logs["--limit=1001"] = FIRST_PAGE
    picker.answers = ["Cloud Run", "All resources", "All operations", "more", "older"]
    assert gcp("audit", "--since=7d") == 0
    first, second = reads(fake_cloud)
    assert first[:6] == second[:6]
    assert first[7:] == second[7:]
    start, end = re.findall(r'timestamp[<>]=?"([^"]+)"', first[3])
    assert datetime.fromisoformat(end) - datetime.fromisoformat(start) == timedelta(
        days=7
    )
    assert second[6] == "--limit=2001"
    assert "Ctrl-L" in "\n".join(picker.headers)
    assert len(picker.rows[3].splitlines()) == 1
    assert len(picker.rows[4].splitlines()) == 3
    assert "west@example.com" in picker.rows[4].splitlines()[0]
    output = capsys.readouterr().out
    assert "older@example.com" in output
    assert "ERROR (7)" in output


def test_audit_cancels_at_the_history_picker_without_printing_an_entry(
    gcp, logs, picker, capsys
):
    picker.answers = ["All services", "All resources", "All operations", "cancel"]
    assert gcp("audit") == 130
    assert not capsys.readouterr().out
    assert len(picker.rows[3].splitlines()) == 4


@pytest.mark.parametrize("since", ["", "0m", "1w", "-1h", "1.5d"])
def test_audit_rejects_an_invalid_duration_before_searching(
    fake_cloud, gcp, logs, picker, since
):
    assert gcp("audit", "--since", since) == 2
    assert not fake_cloud.calls
    assert not picker.rows


def test_audit_reports_missing_logs_and_failed_searches_without_opening_fzf(
    fake_cloud, gcp, logs, picker, capsys
):
    logs["--limit=1001"] = []
    assert gcp("audit") == 0
    assert_ordered(
        capsys.readouterr().out, "No Admin Activity logs", "sample-project", "24h"
    )
    fake_cloud.reply("gcloud", "logging", "read", stderr="PERMISSION_DENIED\n", code=3)
    assert gcp("audit") == 3
    output = capsys.readouterr()
    assert not output.out
    assert output.err == "PERMISSION_DENIED\n"
    assert not picker.rows


def test_audit_preserves_first_seen_order_and_shows_full_history_for_all_filters(
    gcp, logs, picker
):
    picker.answers = ["All services", "All resources", "All operations", "deploy"]
    assert gcp("audit") == 0
    assert [line.split("\t")[1] for line in picker.rows[0].splitlines()] == [
        "All services (4)",
        "other.example.com (1)",
        "Cloud Run  run.googleapis.com (3)",
    ]
    assert (
        "2026-12-30 12:30:00  deploy@example.com  DeleteService  OK  run.googleapis.com  namespaces/p/services/api  asia-northeast1  via alice@example.com  initiated by user:bob@example.com"
        in picker.rows[3]
    )
    assert any(
        "Entry (JST) > " in header and "--no-sort" in header
        for header in picker.headers
    )
    assert len(re.findall("--no-sort", "\n".join(picker.headers))) == 1
    assert "ctrl-l:become" not in "\n".join(picker.headers)


def test_audit_exits_when_fzf_fails_without_loading_another_page_or_printing_a_detail(
    fake_cloud, gcp, logs, picker, capsys
):
    picker.answers = ["missing"]
    assert gcp("audit") == 1
    assert not capsys.readouterr().out
    assert len(reads(fake_cloud)) == 1
    assert len(picker.rows) == 1


def test_loading_more_at_the_operation_step_keeps_the_chosen_service_and_region(
    fake_cloud, gcp, logs, picker, capsys
):
    logs["--limit=1001"] = FIRST_PAGE
    picker.answers = ["Cloud Run", "api  us-west1", "more", "DeleteService", "west"]
    assert gcp("audit") == 0
    assert "west@example.com" in capsys.readouterr().out
    assert "DeleteService (1)" in picker.rows[3]
    assert len(picker.rows[4].splitlines()) == 1
    assert len(reads(fake_cloud)) == 2
