import os
import re
from pathlib import Path

import pytest

from gcp_cli.resources import show_resources

from ..support import run, stub, workflow


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/config")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv("LOCATION", "us-central1")
    monkeypatch.setenv("ASSETS", f"{tmp_path}/assets")
    Path(os.environ["ASSETS"]).write_text("[]\n")
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
printf '%s\n' "$@" >>"$CALLS"
cat "$ASSETS"
if [[ -n ${FAILURE:-} ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
""",
    )


def test_resources_searches_common_types_across_the_project_without_a_billing_export_or_a_result_limit(
    monkeypatch,
):
    monkeypatch.delenv("BILLING_TABLE", raising=False)
    result = run(*workflow("resources.show_resources"), separate=True)
    assert "0 services, 0 resources" in result.stdout.splitlines()
    assert "gcp resources --all" in result.stdout
    assert (
        "\n".join(
            line
            for line in Path(os.environ["CALLS"]).read_text().splitlines()
            if not line.startswith("--asset-types=")
        )
        == r"""asset
search-all-resources
--scope=projects/sample-project
--read-mask=assetType,displayName,name,location,state
--format=json
--quiet
--page-size=500"""
    )
    types = (
        next(
            line
            for line in Path(os.environ["CALLS"]).read_text().splitlines()
            if line.startswith("--asset-types=")
        )
        .removeprefix("--asset-types=")
        .replace(",", "\n")
    )
    assert "compute.googleapis.com/Instance" in types.splitlines()
    assert "container.googleapis.com/Cluster" in types.splitlines()
    assert "sqladmin.googleapis.com/Instance" in types.splitlines()
    assert "run.googleapis.com/Service" in types.splitlines()
    assert not re.search("/(Revision|Pod|Table|BackupRun)$", types, re.MULTILINE)


def test_resources_groups_by_service_type_and_location_counting_stopped_instances_and_sampling_sorted_names():
    Path(os.environ["ASSETS"]).write_text(r"""[
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"instances/worker-123","displayName":"worker","state":"TERMINATED"},
  {"assetType":"sqladmin.googleapis.com/Instance","location":"us-east1","name":"mysql"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-2"},
  {"assetType":"compute.googleapis.com/Disk","location":"us-east1-b","name":"//compute.googleapis.com/projects/p/zones/us-east1-b/disks/data"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-c","name":"api-3"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-1"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"batch"}
]
""")
    result = run(*workflow("resources.show_resources"), separate=True)
    assert [line.split() for line in result.stdout.splitlines()] == [
        line.split()
        for line in r"""Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
Compute Engine (compute)
  Disk      1  us-east1-b  data
  Instance  4  us-east1-b  api-1, api-2, batch, +1
  Instance  1  us-east1-c  api-3
Cloud SQL (sqladmin)
  Instance  1  us-east1    mysql

2 services, 7 resources""".splitlines()
    ]


def test_resources_all_searches_without_a_type_filter_and_reports_unfamiliar_services_and_missing_locations(
    capsys,
):
    Path(os.environ["ASSETS"]).write_text(r"""[
  {"assetType":"apps.k8s.io/Deployment","name":"web"},
  {"assetType":"run.googleapis.com/Revision","name":"v1","location":"us-east1"},
  {"assetType":"dns.googleapis.com/ManagedZone","name":"zones/public","location":"global"}
]
""")
    show_resources(all_types=True)
    result = capsys.readouterr()
    assert "--page-size=500" in Path(os.environ["CALLS"]).read_text().splitlines()
    assert [line.split() for line in result.out.splitlines()] == [
        line.split()
        for line in r"""Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
apps.k8s.io
  Deployment  1  -         web
dns
  ManagedZone 1  global    public
Cloud Run (run)
  Revision    1  us-east1  v1

3 services, 3 resources""".splitlines()
    ]
    assert "--asset-types" not in Path(os.environ["CALLS"]).read_text()


def test_resources_service_lists_every_matching_resource_with_its_location_and_state():
    Path(os.environ["ASSETS"]).write_text(r"""[
  {"assetType":"compute.googleapis.com/Instance","name":"web","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"api","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"db","location":"us-east1-b","state":"TERMINATED"},
  {"assetType":"compute.googleapis.com/Instance","name":"batch","location":"us-east1-b"},
  {"assetType":"compute.googleapis.com/Firewall","name":"allow-https","location":"global"}
]
""")
    result = run(*workflow("resources.show_resources", "compute"), separate=True)
    assert "--page-size=500" in Path(os.environ["CALLS"]).read_text().splitlines()
    assert (
        "--asset-types=^compute\\.googleapis\\.com/.*"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert [line.split() for line in result.stdout.splitlines()] == [
        line.split()
        for line in r"""Project  sample-project

TYPE      NAME         LOCATION    STATE
Firewall  allow-https  global      -
Instance  api          us-east1-b  RUNNING
Instance  batch        us-east1-b  -
Instance  db           us-east1-b  TERMINATED
Instance  web          us-east1-b  RUNNING""".splitlines()
    ]


def test_resources_distinguishes_equally_named_resources_in_different_namespaces():
    Path(os.environ["ASSETS"]).write_text(r"""[
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/production/deployments/web","displayName":"web"},
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/staging/deployments/web","displayName":"web"}
]
""")
    result = run(*workflow("resources.show_resources", "apps.k8s.io"), separate=True)
    assert (
        "--asset-types=^apps\\.k8s\\.io/.*"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert "namespaces/production/deployments/web" in result.stdout
    assert "namespaces/staging/deployments/web" in result.stdout


def test_resources_identifies_an_empty_service_search():
    result = run(*workflow("resources.show_resources", "run"), separate=True)
    assert "No resources found for run." in result.stdout.splitlines()


def test_resources_rejects_conflicting_modes_service_patterns_and_missing_projects_before_searching():
    for service, all_types in [("run", True), ("", False), (".*", False)]:
        with pytest.raises(SystemExit) as error:
            show_resources(service, all_types)
        assert error.value.code == 2
    result = run(
        *workflow("resources.show_resources"),
        code=2,
        separate=True,
        CLOUDSDK_CORE_PROJECT="",
    )
    assert "gcp use" in result.stderr
    assert not Path(os.environ["CALLS"]).exists()


def test_resources_preserves_gcloud_errors_and_never_prints_an_incomplete_report():
    for failure in ["PERMISSION_DENIED", "SERVICE_DISABLED"]:
        result = run(
            *workflow("resources.show_resources"),
            code=3,
            separate=True,
            FAILURE=failure,
        )
        assert result.stderr == failure
        assert not result.stdout
