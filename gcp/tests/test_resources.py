import json
import re
import subprocess

import pytest

from gcp_cli.commands.resources import show_resources

SEARCH = ("gcloud", "asset", "search-all-resources")


@pytest.fixture(autouse=True)
def prepare(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="sample-project")
    fake_cloud.reply(*SEARCH, stdout="[]")


def searches(fake_cloud):
    return [call for call in fake_cloud.calls if call[:3] == SEARCH]


def rows(text):
    return [line.split() for line in text.splitlines()]


def test_resources_searches_common_types_across_the_project_without_a_billing_export_or_a_result_limit(
    fake_cloud, capsys
):
    show_resources()
    out = capsys.readouterr().out
    assert "0 services, 0 resources" in out.splitlines()
    assert "gcp resources --all" in out
    (call,) = searches(fake_cloud)
    assert [arg for arg in call if not arg.startswith("--asset-types=")] == [
        *SEARCH,
        "--scope=projects/sample-project",
        "--read-mask=assetType,displayName,name,location,state",
        "--format=json",
        "--quiet",
        "--page-size=500",
    ]
    types = (
        next(arg for arg in call if arg.startswith("--asset-types="))
        .removeprefix("--asset-types=")
        .replace(",", "\n")
    )
    assert "compute.googleapis.com/Instance" in types.splitlines()
    assert "container.googleapis.com/Cluster" in types.splitlines()
    assert "dns.googleapis.com/ManagedZone" in types.splitlines()
    assert "sqladmin.googleapis.com/Instance" in types.splitlines()
    assert "run.googleapis.com/Service" in types.splitlines()
    assert not re.search("/(Revision|Pod|Table|BackupRun)$", types, re.MULTILINE)


def test_resources_groups_by_service_type_and_location_counting_stopped_instances_and_sampling_sorted_names(
    fake_cloud, capsys
):
    fake_cloud.reply(
        *SEARCH,
        stdout=r"""[
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"instances/worker-123","displayName":"worker","state":"TERMINATED"},
  {"assetType":"sqladmin.googleapis.com/Instance","location":"us-east1","name":"mysql"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-2"},
  {"assetType":"compute.googleapis.com/Disk","location":"us-east1-b","name":"//compute.googleapis.com/projects/p/zones/us-east1-b/disks/data"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-c","name":"api-3"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-1"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"batch"}
]
""",
    )
    show_resources()
    assert rows(capsys.readouterr().out) == rows(
        r"""Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
Compute Engine (compute)
  Disk      1  us-east1-b  data
  Instance  4  us-east1-b  api-1, api-2, batch, +1
  Instance  1  us-east1-c  api-3
Cloud SQL (sqladmin)
  Instance  1  us-east1    mysql

2 services, 7 resources"""
    )


def test_resources_all_searches_without_a_type_filter_and_reports_unfamiliar_services_and_missing_locations(
    fake_cloud, capsys
):
    fake_cloud.reply(
        *SEARCH,
        stdout=r"""[
  {"assetType":"apps.k8s.io/Deployment","name":"web"},
  {"assetType":"run.googleapis.com/Revision","name":"v1","location":"us-east1"},
  {"assetType":"dns.googleapis.com/ManagedZone","name":"zones/public","location":"global"}
]
""",
    )
    show_resources(all_types=True)
    (call,) = searches(fake_cloud)
    assert "--page-size=500" in call
    assert rows(capsys.readouterr().out) == rows(
        r"""Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
apps.k8s.io
  Deployment  1  -         web
Cloud DNS (dns)
  ManagedZone 1  global    public
Cloud Run (run)
  Revision    1  us-east1  v1

3 services, 3 resources"""
    )
    assert not any(arg.startswith("--asset-types") for arg in call)


def test_resources_service_lists_every_matching_resource_with_its_location_and_state(
    fake_cloud, capsys
):
    fake_cloud.reply(
        *SEARCH,
        stdout=r"""[
  {"assetType":"compute.googleapis.com/Instance","name":"web","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"api","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"db","location":"us-east1-b","state":"TERMINATED"},
  {"assetType":"compute.googleapis.com/Instance","name":"batch","location":"us-east1-b"},
  {"assetType":"compute.googleapis.com/Firewall","name":"allow-https","location":"global"}
]
""",
    )
    show_resources("compute")
    (call,) = searches(fake_cloud)
    assert "--page-size=500" in call
    assert "--asset-types=^compute\\.googleapis\\.com/.*" in call
    assert rows(capsys.readouterr().out) == rows(
        r"""Project  sample-project

TYPE      NAME         LOCATION    STATE
Firewall  allow-https  global      -
Instance  api          us-east1-b  RUNNING
Instance  batch        us-east1-b  -
Instance  db           us-east1-b  TERMINATED
Instance  web          us-east1-b  RUNNING"""
    )


def test_resources_distinguishes_equally_named_resources_in_different_namespaces(
    fake_cloud, capsys
):
    fake_cloud.reply(
        *SEARCH,
        stdout=r"""[
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/production/deployments/web","displayName":"web"},
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/staging/deployments/web","displayName":"web"}
]
""",
    )
    show_resources("apps.k8s.io")
    (call,) = searches(fake_cloud)
    assert "--asset-types=^apps\\.k8s\\.io/.*" in call
    out = capsys.readouterr().out
    assert "namespaces/production/deployments/web" in out
    assert "namespaces/staging/deployments/web" in out


def test_resources_identifies_an_empty_service_search(capsys):
    show_resources("run")
    assert "No resources found for run." in capsys.readouterr().out.splitlines()


def test_resources_rejects_invalid_service_patterns_and_missing_projects_before_searching(
    fake_cloud, capsys
):
    for service in ["", ".*"]:
        with pytest.raises(SystemExit) as error:
            show_resources(service)
        assert error.value.code == 2
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="")
    with pytest.raises(SystemExit) as error:
        show_resources()
    assert error.value.code == 2
    assert "gcp use" in capsys.readouterr().err
    assert not searches(fake_cloud)


@pytest.mark.parametrize("code", (1, 3))
def test_resources_raises_gcloud_errors_and_never_prints_an_incomplete_report(
    fake_cloud, capsys, code
):
    fake_cloud.reply(*SEARCH, stdout=json.dumps([]), code=code)
    with pytest.raises(subprocess.CalledProcessError) as error:
        show_resources()
    assert error.value.returncode == code
    assert not capsys.readouterr().out
