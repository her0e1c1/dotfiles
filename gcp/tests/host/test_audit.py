import json
import re
import shutil
from datetime import datetime, timedelta
from pathlib import Path

import pytest

from ..support import assert_ordered, run, stub


@pytest.fixture(autouse=True)
def prepare(cli, monkeypatch, stub_cloud):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (Path.home() / ".config/gcp").mkdir(parents=True)
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=sample-project\n"
    )
    Path("bin").mkdir(parents=True, exist_ok=True)
    stub(
        Path("cloud"),
        r"""#!/usr/bin/env bash
if [[ $1 == printenv ]]; then
  printf 'CLOUDSDK_CORE_PROJECT=%s\0' "$CLOUDSDK_CORE_PROJECT"
  exit 0
fi
echo "$*" >>calls
if [[ -n $FAILURE ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
if [[ $7 == --limit=1001 && -f first ]]; then
  cat first
else
  cat report
fi
""",
    )
    stub(
        Path("bin/fzf"),
        r"""#!/usr/bin/env python3
import sys
from pathlib import Path

args = sys.argv[1:]
assert args[:5] == ["--no-multi", "--wrap", r"--delimiter=\t", "--with-nth=2..", "--accept-nth=1"]
step = len(Path("steps").read_text().splitlines())
with open("headers", "a") as headers:
    print(" ".join(args), file=headers)
rows = sys.stdin.read()
Path(f"rows-{step}").write_text(rows)
with open("steps", "a") as steps:
    print("picked", file=steps)
match = Path("answers").read_text().splitlines()[step]
if match == "cancel":
    sys.exit(130)
if match == "more":
    assert "ctrl-l:become(echo more)" in args
    print("more")
    sys.exit(0)
for row in rows.splitlines():
    index, label = row.split("\t")
    if match in label:
        print(index)
        sys.exit(0)
sys.exit(1)
""",
    )
    Path("steps").touch()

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

    entries = [
        entry("other@example.com", service="other.example.com"),
        entry("west@example.com", location="us-west1"),
        entry("deploy@example.com"),
        entry("older@example.com", method="ReplaceService", code=7),
    ]
    Path("report").write_text(json.dumps(entries))
    Path("initial").write_text(json.dumps(entries[:2] + [{}] * 999))


def test_audit_chooses_an_exact_resource_and_location_from_logged_changes_and_keeps_the_selected_actor_and_link():
    Path("answers").write_text(
        "Cloud Run\napi  asia-northeast1\nDeleteService\ndeploy\n"
    )
    result = run("gcp", "audit", separate=True)
    assert "logging read" in Path("calls").read_text()
    assert "--limit=1001" in Path("calls").read_text()
    assert len(Path("calls").read_text().splitlines()) == 1
    assert "sample-project" in Path("headers").read_text()
    assert (
        len(re.findall("asia-northeast1", Path("headers").read_text(), re.MULTILINE))
        == 2
    )
    assert "Cloud Run  run.googleapis.com (3)" in Path("rows-0").read_text()
    assert "other.example.com (1)" in Path("rows-0").read_text()
    assert "api  us-west1" in Path("rows-1").read_text()
    assert (
        "api  asia-northeast1  namespaces/p/services/api (2)"
        in Path("rows-1").read_text()
    )
    assert "ReplaceService (1)" in Path("rows-2").read_text()
    assert len(Path("rows-3").read_text().splitlines()) == 1
    assert "deploy@example.com" in Path("rows-3").read_text()
    assert (
        result.stdout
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
https://console.cloud.google.com/logs/query;query=logName%3D%22projects%2Fsample-project%2Flogs%2Fcloudaudit.googleapis.com%252Factivity%22%0Atimestamp%3D%222026-12-30T03%3A30%3A00Z%22%0AinsertId%3D%22selected%22?project=sample-project"""
    )


def test_audit_shows_all_matching_changes_in_server_order_and_loads_more_in_the_same_time_window():
    shutil.move("initial", "first")
    Path("answers").write_text(
        "Cloud Run\nAll resources\nAll operations\nmore\nolder\n"
    )
    result = run("gcp", "audit", "--since=7d", separate=True)
    assert len(Path("calls").read_text().splitlines()) == 2
    first, second = Path("calls").read_text().splitlines()
    assert first.split(" --limit=")[0] == second.split(" --limit=")[0]
    start, end = re.findall(r'timestamp[<>]=?"([^"]+)"', first)
    assert datetime.fromisoformat(end) - datetime.fromisoformat(start) == timedelta(
        days=7
    )
    assert "--limit=2001" in second
    assert "Ctrl-L" in Path("headers").read_text()
    assert len(Path("rows-3").read_text().splitlines()) == 1
    assert len(Path("rows-4").read_text().splitlines()) == 3
    assert "west@example.com" in Path("rows-4").read_text().splitlines()[0]
    assert "older@example.com" in result.stdout
    assert "ERROR (7)" in result.stdout


def test_audit_cancels_at_the_history_picker_without_printing_an_entry():
    Path("answers").write_text("All services\nAll resources\nAll operations\ncancel\n")
    result = run("gcp", "audit", code=130)
    assert not result.stdout
    assert len(Path("rows-3").read_text().splitlines()) == 4


def test_audit_distinguishes_invalid_input_no_logs_and_failed_searches_without_opening_fzf():
    for since in ["", "0m", "1w", "-1h", "1.5d"]:
        run("gcp", "audit", "--since", since, code=2)
    assert not Path("calls").exists()
    Path("report").write_text("[]")
    result = run("gcp", "audit")
    assert_ordered(result.stdout, "No Admin Activity logs", "sample-project", "24h")
    result = run("gcp", "audit", code=3, separate=True, FAILURE="PERMISSION_DENIED")
    assert not result.stdout
    assert result.stderr == "PERMISSION_DENIED"
    assert not (Path("steps").exists() and Path("steps").stat().st_size)


def test_audit_preserves_first_seen_order_and_shows_full_history_for_all_filters():
    Path("answers").write_text("All services\nAll resources\nAll operations\ndeploy\n")
    run("gcp", "audit", separate=True)
    assert (
        "\n".join(
            line.split("\t")[1] for line in Path("rows-0").read_text().splitlines()
        )
        == r"""All services (4)
other.example.com (1)
Cloud Run  run.googleapis.com (3)"""
    )
    assert (
        "2026-12-30 12:30:00  deploy@example.com  DeleteService  OK  run.googleapis.com  namespaces/p/services/api  asia-northeast1  via alice@example.com  initiated by user:bob@example.com"
        in Path("rows-3").read_text()
    )
    assert any(
        "Entry (JST) > " in line and "--no-sort" in line
        for line in Path("headers").read_text().splitlines()
    )
    assert len(re.findall("--no-sort", Path("headers").read_text(), re.MULTILINE)) == 1
    assert "ctrl-l:become" not in Path("headers").read_text()


def test_audit_exits_when_fzf_fails_without_loading_another_page_or_printing_a_detail():
    Path("answers").write_text("missing\n")
    result = run("gcp", "audit", code=1, separate=True)
    assert not result.stdout
    assert len(Path("calls").read_text().splitlines()) == 1
    assert len(Path("steps").read_text().splitlines()) == 1


def test_loading_more_at_the_operation_step_keeps_the_chosen_service_and_region():
    shutil.move("initial", "first")
    Path("answers").write_text("Cloud Run\napi  us-west1\nmore\nDeleteService\nwest\n")
    result = run("gcp", "audit")
    assert "west@example.com" in result.stdout
    assert "DeleteService (1)" in Path("rows-3").read_text()
    assert len(Path("rows-4").read_text().splitlines()) == 1
    assert len(Path("calls").read_text().splitlines()) == 2
