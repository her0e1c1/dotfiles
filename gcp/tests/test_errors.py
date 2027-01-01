import json
from urllib.parse import unquote

import pytest

from gcp_cli import fzf
from gcp_cli.commands import errors, logs

READ = ("gcloud", "logging", "read")
ENTRY = {
    "timestamp": "2026-12-31T15:00:00Z",
    "logName": "projects/demo/logs/stdout",
    "resource": {"type": "cloud_run_revision", "labels": {"service_name": "api"}},
    "severity": "ERROR",
    "textPayload": "GET /users/123 500",
}
OLDER = ENTRY | {
    "timestamp": "2026-12-31T14:59:00Z",
    "textPayload": "GET /users/456 500",
}
OTHER = ENTRY | {"textPayload": "GET /users/123 503"}


@pytest.fixture(autouse=True)
def project(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo")
    fake_cloud.reply(*READ, stdout=json.dumps([OTHER, ENTRY, OLDER]))


def test_table_and_default_window(gcp, fake_cloud, capsys, monkeypatch):
    monkeypatch.setattr(logs.time, "time", lambda: 1767225600)
    assert gcp("errors") == 0
    assert fake_cloud.calls[-1] == (
        *READ,
        'timestamp>="2025-12-31T23:00:00+00:00" AND timestamp<"2026-01-01T00:00:00+00:00" AND severity>=ERROR',
        "--project=demo",
        "--format=json",
        "--quiet",
        "--order=desc",
        "--limit=1001",
    )
    header, columns, first, second = capsys.readouterr().out.splitlines()
    assert header == "demo • Last 1h • 3 errors • 2 groups"
    assert "LAST (JST)" in columns
    assert (
        " ".join(first.split())
        == "2 2027-01-01 00:00:00 Cloud Run api GET /users/:id 500"
    )
    assert second.startswith("1 ") and second.endswith("503")


def test_json_and_filters(gcp, fake_cloud, capsys):
    worker = ENTRY | {
        "resource": {"type": "k8s_container", "labels": {"container_name": "worker"}}
    }
    fake_cloud.reply(*READ, stdout=json.dumps([ENTRY, worker, OLDER]))
    assert gcp("errors", "--json", tty=True) == 0
    report = json.loads(capsys.readouterr().out)
    assert report["groups"] == [
        {
            "count": count,
            "service": service,
            "resource": resource,
            "last_jst": "2027-01-01 00:00:00",
            "error": "GET /users/:id 500",
        }
        for count, service, resource in [(2, "Cloud Run", "api"), (1, "GKE", "worker")]
    ]
    assert gcp("errors", "timeout", "--since", "7d", "--gke", "worker") == 0
    assert fake_cloud.calls[-1][3].endswith(
        'severity>=ERROR AND resource.type="k8s_container" AND resource.labels.container_name="worker" AND "timeout"'
    )
    assert "Last 7d" in capsys.readouterr().out
    assert gcp("errors", "--run", "api") == 0
    assert 'resource.labels.service_name="api"' in fake_cloud.calls[-1][3]


def test_normalization():
    assert errors.normalize("HTTP/2 retry 1/3") == "HTTP/2 retry 1/3"
    assert (
        errors.normalize("GET https://demo/users/42 500")
        == "GET https://demo/users/:id 500"
    )
    assert (
        errors.normalize("GET /users/23/items/42 503 requestId=abc-12")
        == "GET /users/:id/items/:id 503 requestId=:id"
    )
    assert errors.normalize('{"request_id": "1234"}') == '{"request_id": ":id"}'
    assert (
        errors.normalize("failed 12345678-abcd-4567-89ab-0123456789ab at 30s")
        == "failed :id at 30s"
    )


def test_browse_original_entries(gcp, capsys, monkeypatch):
    pages = []

    def choose(rows, *options):
        pages.append((rows, options))
        return str(len(pages) - 1)

    monkeypatch.setattr(fzf, "fzf", choose)
    assert gcp("errors", tty=True) == 0
    assert "--no-sort" in pages[0][1] and "/users/:id" in pages[0][0]
    assert "/users/123" in pages[1][0] and "503" not in pages[1][0]
    detail, url = capsys.readouterr().out.split("\nLogs Explorer\n")
    assert json.loads(detail) == OLDER
    assert 'timestamp="2026-12-31T14:59:00Z"' in unquote(url)


@pytest.mark.parametrize("size", [0, 1000, 1001])
def test_limit(gcp, fake_cloud, capsys, size):
    fake_cloud.reply(*READ, stdout=json.dumps(([ENTRY] * 1000 + [OTHER])[:size]))
    assert gcp("errors", "--json") == 0
    report = json.loads(capsys.readouterr().out)
    assert report["truncated"] == (size > 1000)
    assert report["count"] == min(size, 1000)
    assert len(report["groups"]) == int(size > 0)
    assert gcp("errors") == 0
    result = capsys.readouterr()
    assert ("Latest 1,000 matches only" in result.out) == (size > 1000)
    assert ("No matching errors" in result.err) == (size == 0)


def test_invalid_and_failure(gcp, fake_cloud):
    assert gcp("errors", "--run", "api", "--gke", "worker") == 2
    assert gcp("errors", "--since", "0m") == 2
    assert not fake_cloud.calls
    fake_cloud.reply(*READ, code=7)
    assert gcp("errors") == 7


@pytest.mark.parametrize("after", ['"', ":", ",", ".", ")"])
def test_path_id_before_punctuation(after):
    assert errors.normalize(f"GET /users/42{after} x") == f"GET /users/:id{after} x"


def test_query_string_is_not_part_of_the_error():
    assert (
        errors.normalize("GET https://demo/orders?id=42&next=/a 500")
        == "GET https://demo/orders 500"
    )
    assert (
        errors.normalize('Get "/orders?id=42": timeout') == 'Get "/orders": timeout'
    )


@pytest.mark.parametrize(
    ("fields", "expected"),
    [
        ({"jsonPayload": {"msg": "query failed", "ts": 1.5}}, "query failed"),
        (
            {"jsonPayload": {"message": "request failed", "error": "refused"}},
            "request failed: refused",
        ),
        ({"jsonPayload": {"error": "refused", "ts": 1.5}}, "refused"),
        (
            {"jsonPayload": {"msg": "failed", "error": {"code": 7}}},
            'failed: {"code": 7}',
        ),
        (
            {
                "protoPayload": {
                    "methodName": "Services.Replace",
                    "status": {"code": 7, "message": "denied"},
                }
            },
            "Services.Replace: denied",
        ),
    ],
)
def test_grouping_uses_the_cause(gcp, fake_cloud, capsys, fields, expected):
    entry = {key: value for key, value in ENTRY.items() if key != "textPayload"}
    fake_cloud.reply(*READ, stdout=json.dumps([entry | fields]))
    assert gcp("errors", "--json") == 0
    assert json.loads(capsys.readouterr().out)["groups"][0]["error"] == expected
