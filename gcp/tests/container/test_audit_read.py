import os
from pathlib import Path
from urllib.parse import unquote

import pytest

from gcp_cli.audit import read_report
from gcp_cli.runner import handle_errors

from ..support import stub


def read(since="24h", limit=1000):
    with handle_errors():
        return read_report(since, 1767225600, limit)


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv("LOGS", f"{tmp_path}/logs")
    Path(os.environ["LOGS"]).write_text("[]\n")
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
printf '%s\n' "$@" >"$CALLS"
cat "$LOGS"
if [[ -n $FAILURE ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
""",
    )


def test_audit_reads_only_the_selected_project_s_admin_activity_in_a_fixed_window_and_requests_one_extra_entry():
    assert read() == {"project": "sample-project", "more": False, "entries": []}
    assert (
        "\n".join(
            line
            for line in Path(os.environ["CALLS"]).read_text().splitlines()
            if not line.startswith("--format=")
        )
        == r"""logging
read
logName="projects/sample-project/logs/cloudaudit.googleapis.com%2Factivity" AND timestamp>="2025-12-31T00:00:00+00:00" AND timestamp<"2026-01-01T00:00:00+00:00"
--project=sample-project
--order=desc
--limit=1001
--quiet"""
    )
    assert "--format=json(" in Path(os.environ["CALLS"]).read_text()
    read("30m")
    assert (
        'timestamp>="2025-12-31T23:30:00+00:00"'
        in Path(os.environ["CALLS"]).read_text()
    )
    read("7d")
    assert (
        'timestamp>="2025-12-25T00:00:00+00:00"'
        in Path(os.environ["CALLS"]).read_text()
    )


def test_audit_preserves_the_delegation_chain_and_precise_log_link_without_exposing_raw_payloads_or_the_extra_entry():
    Path(os.environ["LOGS"]).write_text(r"""[
  {"timestamp":"2025-12-31T23:01:02.123456789Z","insertId":"a/b+&\"c","resource":{"labels":{"region":"other"}},
   "protoPayload":{"serviceName":"run.googleapis.com","methodName":"google.cloud.run.v2.Services.UpdateService",
    "resourceName":"projects/sample-project/locations/asia-northeast1/services/api",
    "request":{"value":"sensitive"},"authenticationInfo":{"principalEmail":"deploy@example.com",
     "serviceAccountDelegationInfo":[{"principalSubject":"principal://ci"},{"firstPartyPrincipal":{"principalEmail":"build@example.com"}}],
     "serviceDelegationHistory":{"originalPrincipal":"user:alice@example.com"}}}},
  {"insertId":"extra"}
]
""")
    report = read(limit=1)
    assert "sensitive" not in str(report)
    assert "extra" not in str(report)
    assert report["more"]
    (entry,) = report["entries"]
    assert entry["time"] == "2026-01-01 08:01:02"
    assert entry["actor"] == "deploy@example.com"
    assert entry["delegatedBy"] == ["principal://ci", "build@example.com"]
    assert entry["originalPrincipal"] == "user:alice@example.com"
    assert entry["location"] == "asia-northeast1"
    assert (
        entry["resource"]
        == "projects/sample-project/locations/asia-northeast1/services/api"
    )
    assert entry["url"].startswith("https://console.cloud.google.com/logs/query;query=")
    assert entry["url"].endswith("?project=sample-project")
    assert "a%2Fb%2B%26%5C%22c" in entry["url"]
    query = unquote(entry["url"].split("query=")[1].split("?")[0])
    assert (
        'logName="projects/sample-project/logs/cloudaudit.googleapis.com%2Factivity"'
        in query
    )
    assert 'timestamp="2025-12-31T23:01:02.123456789Z"' in query


def test_audit_distinguishes_an_operation_start_completion_and_failure_sanitizes_display_text_and_handles_missing_identities():
    Path(os.environ["LOGS"]).write_text(r"""[
  {"operation":{"last":true},"protoPayload":{"status":{"code":7},"authenticationInfo":{"principalSubject":"principal://ci"}}},
  {"operation":{"first":true,"last":true},"protoPayload":{"authenticationInfo":{"principalEmail":"alice@example.com"}}},
  {"operation":{"first":true},"resource":{"labels":{"location":"us-east1"}},"protoPayload":{"resourceName":"namespaces/p/services/api\n\t\u001b"}}
]
""")
    entries = read()["entries"]
    assert [e["result"] for e in entries] == ["ERROR (7)", "OK", "STARTED"]
    assert [e["actor"] for e in entries] == [
        "principal://ci",
        "alice@example.com",
        "Unknown",
    ]
    assert entries[2]["location"] == "us-east1"
    assert entries[2]["resource"] == "namespaces/p/services/api   "
    assert entries[2]["url"] == ""


def test_audit_rejects_invalid_durations_and_missing_projects_before_reading_logs_and_preserves_gcloud_errors(
    monkeypatch, capfd
):
    for since in ["0h", "30", "1w", "9999999999d"]:
        with pytest.raises(SystemExit) as error:
            read(since)
        assert error.value.code == 2
    capfd.readouterr()
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "")
    with pytest.raises(SystemExit) as error:
        read()
    assert error.value.code == 2
    assert "gcp use" in capfd.readouterr().err
    assert not Path(os.environ["CALLS"]).exists()
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv("FAILURE", "PERMISSION_DENIED")
    with pytest.raises(SystemExit) as error:
        read()
    assert error.value.code == 3
    captured = capfd.readouterr()
    assert captured.err.strip() == "PERMISSION_DENIED"
    assert not captured.out
