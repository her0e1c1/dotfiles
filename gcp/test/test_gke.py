import json
from io import BytesIO
from unittest.mock import Mock
from urllib.error import HTTPError

import pytest

from gcp_cli.workers import gke

OLD = "192.0.2.1/32"
NEW = "192.0.2.10/32"
OFFICE = {"cidrBlock": "198.51.100.0/24", "displayName": "tokyo office"}
SCOPE = ["--project", "test-project", "--location", "test-zone"]
CLUSTER = "test-project/test-zone/test-cluster"


@pytest.fixture(autouse=True)
def record(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", str(tmp_path))
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "test-project")
    monkeypatch.setenv("GKE_LOCATION", "test-zone")
    monkeypatch.setenv("CLUSTER_NAME", "test-cluster")
    path = tmp_path / "authorized-cidr" / "test-project_test-zone_test-cluster"
    path.parent.mkdir()
    path.write_text(OLD + "\n")
    return path


def describe(networks, etag="1"):
    return json.dumps(
        {
            "etag": etag,
            "controlPlaneEndpointsConfig": {
                "ipEndpointsConfig": {"authorizedNetworksConfig": networks}
            },
        }
    )


@pytest.fixture(autouse=True)
def cloud(monkeypatch):
    cloud = Mock()
    cloud.run.return_value.returncode = 0
    cloud.run.return_value.stdout = describe(
        {"enabled": True, "cidrBlocks": [OFFICE, {"cidrBlock": OLD}]}
    )
    cloud.check_output.return_value = "stub-token\n"
    monkeypatch.setattr(gke, "subprocess", cloud)
    return cloud


@pytest.fixture(autouse=True)
def api(monkeypatch):
    api = Mock(side_effect=[BytesIO(b"192.0.2.10"), BytesIO(b'{"name":"operation-1"}')])
    monkeypatch.setattr(gke, "urlopen", api)
    return api


def update(api):
    assert api.call_count == 2
    assert api.call_args_list[0].args[0] == "https://api.ipify.org"
    request = api.call_args.args[0]
    assert request.method == "PUT"
    assert (
        request.full_url
        == "https://container.googleapis.com/v1/projects/test-project/locations/test-zone/clusters/test-cluster"
    )
    assert request.get_header("Authorization") == "Bearer stub-token"
    assert b"stub-token" not in request.data
    body = json.loads(request.data)["update"]
    assert body["etag"] == "1"
    return body["desiredControlPlaneEndpointsConfig"]["ipEndpointsConfig"][
        "authorizedNetworksConfig"
    ]


def test_auth(cloud, api):
    gke.main(["auth"])
    cloud.run.assert_called_once_with(
        ["gcloud", "container", "clusters", "get-credentials", "test-cluster", *SCOPE],
        check=True,
    )
    api.assert_not_called()


@pytest.mark.parametrize(
    "name", ["CLUSTER_NAME", "CLOUDSDK_CORE_PROJECT", "GKE_LOCATION", "CLOUDSDK_CONFIG"]
)
def test_missing_settings_stop_before_any_request(name, monkeypatch, cloud, api):
    monkeypatch.delenv(name)
    with pytest.raises(SystemExit, match=name):
        gke.main(["network"])
    cloud.run.assert_not_called()
    api.assert_not_called()


def test_unknown_flag_stops_before_any_request(cloud, api):
    with pytest.raises(SystemExit) as stopped:
        gke.main(["network", "--dryrun"])
    assert stopped.value.code == 2
    cloud.run.assert_not_called()
    api.assert_not_called()


@pytest.mark.parametrize("address", [b"1000.2.3.4", b"2001:db8::", b""])
def test_invalid_ip_is_rejected(address, cloud, api):
    api.side_effect = [BytesIO(address)]
    with pytest.raises(SystemExit, match="IPv4"):
        gke.main(["network"])
    cloud.run.assert_not_called()


def test_preview(record, api, cloud, capsys):
    gke.main(["network", "--dry-run"])
    assert capsys.readouterr().out.splitlines() == [
        f"Dry run for cluster {CLUSTER}",
        f"Add {NEW}",
        f"Remove {OLD}",
    ]
    assert record.read_text().strip() == OLD
    assert api.call_count == 1
    cloud.check_output.assert_not_called()


def test_preview_does_not_create_directory(record, api):
    record.unlink()
    record.parent.rmdir()
    gke.main(["network", "--dry-run"])
    assert not record.parent.exists()
    assert api.call_count == 1


@pytest.mark.parametrize("failed", [True, False])
def test_read_failure_or_missing_etag_changes_nothing(record, cloud, api, failed):
    cloud.run.return_value.returncode = int(failed)
    cloud.run.return_value.stdout = describe({"enabled": True}, etag=None)
    with pytest.raises(SystemExit, match="Failed to read" if failed else "etag"):
        gke.main(["network"])
    assert record.read_text().strip() == OLD
    assert api.call_count == 1


def test_network_update_preserves_office_and_uses_token_only_in_header(record, cloud, api, capsys):
    gke.main(["network"])
    assert update(api)["cidrBlocks"] == [OFFICE, {"cidrBlock": NEW}]
    assert record.read_text().strip() == NEW
    assert cloud.run.call_args_list[0].args[0][:-1] == [
        "gcloud",
        "container",
        "clusters",
        "describe",
        "test-cluster",
        *SCOPE,
    ]
    assert cloud.run.call_args.args[0] == [
        "gcloud",
        "container",
        "operations",
        "wait",
        "operation-1",
        *SCOPE,
    ]
    output = capsys.readouterr()
    assert "stub-token" not in output.out + output.err + str(cloud.mock_calls)


def test_empty_list_preserves_other_settings(cloud, api):
    settings = {
        "enabled": True,
        "privateEndpointEnforcementEnabled": True,
        "gcpPublicCidrsAccessEnabled": False,
    }
    cloud.run.return_value.stdout = describe(settings)
    gke.main(["network"])
    assert update(api) == {**settings, "cidrBlocks": [{"cidrBlock": NEW}]}


@pytest.mark.parametrize(
    "previous,dry_run,keep", [(NEW, False, True), (OLD, False, False), (OLD, True, True)]
)
def test_current_ip_already_authorized(record, cloud, api, previous, dry_run, keep):
    record.write_text(previous)
    cloud.run.return_value.stdout = describe({"enabled": True, "cidrBlocks": [{"cidrBlock": NEW}]})
    gke.main(["network", "--dry-run"] if dry_run else ["network"])
    assert api.call_count == 1
    assert record.exists() == keep
    if keep:
        assert record.read_text() == previous


def test_current_ip_owned_by_another_user_only_drops_previous(record, cloud, api):
    cloud.run.return_value.stdout = describe(
        {"enabled": True, "cidrBlocks": [{"cidrBlock": NEW}, {"cidrBlock": OLD}]}
    )
    gke.main(["network"])
    assert update(api)["cidrBlocks"] == [{"cidrBlock": NEW}]
    assert not record.exists()


def test_missing_record_keeps_every_other_user(record, api):
    record.unlink()
    gke.main(["network"])
    assert update(api)["cidrBlocks"] == [OFFICE, {"cidrBlock": OLD}, {"cidrBlock": NEW}]


@pytest.mark.parametrize("config", [{}, {"enabled": False}])
@pytest.mark.parametrize("dry_run", [True, False])
def test_disabled_networks(record, cloud, api, capsys, config, dry_run):
    cloud.run.return_value.stdout = describe(config)
    gke.main(["network", "--dry-run"] if dry_run else ["network"])
    assert api.call_count == 1
    assert record.exists() == dry_run
    assert f"disabled on cluster {CLUSTER}" in capsys.readouterr().out


@pytest.mark.parametrize("parent", [True, False])
def test_unwritable_record_aborts_before_update(record, api, parent):
    record.unlink()
    if parent:
        record.parent.rmdir()
        record.parent.write_text("keep")
    else:
        record.mkdir()
    with pytest.raises(SystemExit, match="was not changed") as error:
        gke.main(["network"])
    assert str(record) in str(error.value)
    assert api.call_count == 1
    if parent:
        assert record.parent.read_text() == "keep"


@pytest.mark.parametrize(
    "code,status,hint",
    [(409, "ABORTED", "Run again with --dry-run"), (403, "PERMISSION_DENIED", "Failed to update")],
)
def test_rejected_or_concurrent_update_preserves_record(
    record, cloud, api, capsys, code, status, hint
):
    error = HTTPError(
        "url", code, status, {}, BytesIO(json.dumps({"error": {"status": status}}).encode())
    )
    api.side_effect = [BytesIO(b"192.0.2.10"), error]
    with pytest.raises(SystemExit, match=hint) as stopped:
        gke.main(["network"])
    update(api)
    assert CLUSTER in str(stopped.value)
    assert status in capsys.readouterr().err
    assert record.read_text().strip() == OLD
    assert list(record.parent.iterdir()) == [record]
    assert cloud.run.call_count == 1


@pytest.mark.parametrize("failure", ["wait", "save"])
def test_repair_instruction_after_accepted_update(record, cloud, api, failure):
    def run(command, **kwargs):
        if command[2] == "operations":
            if failure == "save":
                record.unlink()
                record.mkdir()
            return Mock(returncode=int(failure == "wait"))
        return cloud.run.return_value

    cloud.run.side_effect = run
    with pytest.raises(SystemExit, match=CLUSTER) as error:
        gke.main(["network"])
    assert f"echo {NEW} >{record}" in str(error.value)
    assert update(api)["cidrBlocks"][-1] == {"cidrBlock": NEW}
    assert list(record.parent.iterdir()) == [record]
    if failure == "wait":
        assert record.read_text().strip() == OLD
