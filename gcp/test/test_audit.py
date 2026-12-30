import json
import subprocess
import sys
from subprocess import CompletedProcess
from urllib.parse import unquote

import pytest

from gcp_cli import audit

PROJECT = "sample-project"
LOG = "projects/sample-project/logs/cloudaudit.googleapis.com%2Factivity"
UNTIL = 1767225600


def event(
    actor="deploy",
    region="asia-northeast1",
    service="run.googleapis.com",
    method="google.cloud.run.v1.Services.DeleteService",
    code=0,
):
    return {
        "timestamp": "2026-12-30T03:30:00Z",
        "resource": {"labels": {"location": region}},
        "protoPayload": {
            "resourceName": "namespaces/p/services/api",
            "serviceName": service,
            "methodName": method,
            "status": {"code": code},
            "authenticationInfo": {
                "principalEmail": f"{actor}@example.com",
                "serviceAccountDelegationInfo": [
                    {"firstPartyPrincipal": {"principalEmail": "alice@example.com"}}
                ],
                "serviceDelegationHistory": {"originalPrincipal": "user:bob@example.com"},
            },
        },
    }


@pytest.fixture
def logs():
    return [
        event("other", service="other.example.com"),
        event("west", region="us-west1"),
        event(),
        event("older", method="ReplaceService", code=7),
    ]


@pytest.mark.parametrize(
    "since,start",
    [("24h", "2025-12-31T00:00:00"), ("30m", "2025-12-31T23:30:00"), ("7d", "2025-12-25T00:00:00")],
)
def test_reads_only_admin_activity_in_fixed_window_with_one_extra_entry(commands, since, start):
    commands.return_value.stdout = "[]"
    assert audit.read(PROJECT, since, UNTIL, 1000) == ([], False)
    args = commands.call_args.args[0][1:]
    assert args[:7] == (
        "gcloud",
        "logging",
        "read",
        f'logName="{LOG}" AND timestamp>="{start}+00:00" AND timestamp<"2026-01-01T00:00:00+00:00"',
        "--project=sample-project",
        "--order=desc",
        "--limit=1001",
    )
    assert args[7].startswith("--format=json(")
    assert "protoPayload.request" not in args[7]
    assert args[8:] == ("--quiet",)
    assert commands.call_args.kwargs["stdin"] == subprocess.DEVNULL


def test_preserves_delegation_and_precise_link_without_payload_or_extra_entry(commands):
    resource = "projects/sample-project/locations/asia-northeast1/services/api"
    log = event(region="other")
    log.update(timestamp="2025-12-31T23:01:02.123456789Z", insertId='a/b+&"c')
    log["protoPayload"].update(resourceName=resource, request={"value": "sensitive"})
    log["protoPayload"]["authenticationInfo"]["serviceAccountDelegationInfo"].insert(
        0, {"principalSubject": "principal://ci"}
    )
    commands.return_value.stdout = json.dumps([log, {"insertId": "extra"}])
    entries, more = audit.read(PROJECT, "24h", UNTIL, 1)
    assert more
    (entry,) = entries
    assert "sensitive" not in str(entry) and "extra" not in str(entry)
    assert entry["time"] == "2026-01-01 08:01:02"
    assert entry["actor"] == "deploy@example.com"
    assert entry["delegatedBy"] == ["principal://ci", "alice@example.com"]
    assert entry["originalPrincipal"] == "user:bob@example.com"
    assert entry["location"] == "asia-northeast1"
    assert entry["resource"] == resource
    url = entry["url"]
    assert url.startswith("https://console.cloud.google.com/logs/query;query=")
    assert url.endswith("?project=sample-project")
    assert "a%2Fb%2B%26%5C%22c" in url
    query = unquote(url.split("query=")[1].split("?")[0])
    assert f'logName="{LOG}"' in query
    assert 'timestamp="2025-12-31T23:01:02.123456789Z"' in query


def test_sanitizes_text_and_distinguishes_operation_start_finish_failure(commands):
    commands.return_value.stdout = json.dumps(
        [
            {
                "operation": {"last": True},
                "protoPayload": {
                    "status": {"code": 7},
                    "authenticationInfo": {"principalSubject": "principal://ci"},
                },
            },
            {
                "operation": {"first": True, "last": True},
                "protoPayload": {"authenticationInfo": {"principalEmail": "alice@example.com"}},
            },
            {
                "operation": {"first": True},
                "resource": {"labels": {"location": "us-east1"}},
                "protoPayload": {"resourceName": "namespaces/p/services/api\n\t\x1b"},
            },
        ]
    )
    entries, _ = audit.read(PROJECT, "24h", UNTIL, 1000)
    assert [e["result"] for e in entries] == ["ERROR (7)", "OK", "STARTED"]
    assert [e["actor"] for e in entries] == ["principal://ci", "alice@example.com", "Unknown"]
    assert entries[2]["location"] == "us-east1"
    assert entries[2]["resource"] == "namespaces/p/services/api   "
    assert entries[2]["url"] == ""


def picked(choice):
    return CompletedProcess([], 0, str(choice))


def test_select_exact_location_operation_actor_and_link(cli, target_env, commands, logs):
    commands.side_effect = [picked(json.dumps(logs)), picked(2), picked(2), picked(1), picked(0)]
    result = cli("audit")
    read, services, resources, operations, history = commands.call_args_list
    assert "--limit=1001" in read.args[0]
    for call in (services, resources, operations, history):
        args = call.args[0]
        assert args[0] == "fzf"
        assert "--with-nth=2.." in args and "--accept-nth=1" in args
        assert "sample-project  •  Last 24h" in args[args.index("--header") + 1]
    assert "Cloud Run  run.googleapis.com (3)" in services.kwargs["input"]
    assert "other.example.com (1)" in services.kwargs["input"]
    assert "api  us-west1" in resources.kwargs["input"]
    assert "api  asia-northeast1  namespaces/p/services/api (2)" in resources.kwargs["input"]
    assert "ReplaceService (1)" in operations.kwargs["input"]
    assert "--no-sort" in history.args[0]
    assert len(history.kwargs["input"].splitlines()) == 1
    assert "deploy@example.com" in history.kwargs["input"]
    assert result.stdout.splitlines()[:-1] == [
        "Project       sample-project",
        "Time          2026-12-30 12:30:00 JST",
        "Service       run.googleapis.com",
        "Operation     google.cloud.run.v1.Services.DeleteService",
        "Resource      namespaces/p/services/api",
        "Location      asia-northeast1",
        "Actor         deploy@example.com",
        "Delegated by  alice@example.com",
        "Initiated by  user:bob@example.com",
        "Result        OK",
        "",
        "Logs Explorer",
    ]
    assert result.stdout.splitlines()[-1].startswith(
        "https://console.cloud.google.com/logs/query;query="
    )


def test_ctrl_l_preserves_time_window_filters_and_server_order(cli, target_env, commands, logs):
    rows = [logs[0]] * 999 + logs[1:]
    commands.side_effect = [
        picked(json.dumps(rows[:1001])),
        picked(2),
        picked(0),
        picked(0),
        picked("more"),
        picked(json.dumps(rows)),
        picked(2),
    ]
    result = cli("audit", "--since", "7d")
    first, _, _, _, history, second, more = commands.call_args_list
    assert first.args[0][4] == second.args[0][4]
    assert "--limit=1001" in first.args[0]
    assert "--limit=2001" in second.args[0]
    assert "ctrl-l:become(echo more)" in history.args[0]
    assert "Ctrl-L" in history.args[0][history.args[0].index("--header") + 1]
    assert len(history.kwargs["input"].splitlines()) == 1
    assert len(more.kwargs["input"].splitlines()) == 3
    assert "west@example.com" in more.kwargs["input"].splitlines()[0]
    assert "older@example.com" in result.stdout
    assert "ERROR (7)" in result.stdout


def test_cancel_at_history_prints_no_entry(cli, target_env, commands, logs):
    commands.side_effect = [
        picked(json.dumps(logs)),
        picked(0),
        picked(0),
        picked(0),
        CompletedProcess([], 130, ""),
    ]
    assert cli("audit", code=130).stdout == ""
    assert len(commands.call_args.kwargs["input"].splitlines()) == 4


@pytest.mark.parametrize("since", ["", "0m", "30", "1w", "-1h", "1.5d", "9999999999d"])
def test_invalid_duration_stops_before_search(cli, target_env, commands, since):
    cli("audit", f"--since={since}", code=2)
    commands.assert_not_called()


def test_missing_project_stops_before_search(cli, commands):
    assert "gcp use" in cli("audit", code=2).stderr
    commands.assert_not_called()


def test_no_logs_skips_picker(cli, target_env, commands):
    commands.return_value.stdout = "[]"
    assert "No Admin Activity logs found in sample-project in the last 24h" in cli("audit").stdout
    commands.assert_called_once()


def test_failed_search_skips_picker_and_preserves_error(cli, target_env, commands):
    def fail(args, **kwargs):
        print("PERMISSION_DENIED", file=sys.stderr)
        return CompletedProcess(args, 3, "")

    commands.side_effect = fail
    result = cli("audit", code=3)
    assert result.stdout == ""
    assert result.stderr.strip() == "PERMISSION_DENIED"
    commands.assert_called_once()
