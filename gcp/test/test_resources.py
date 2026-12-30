import json
import sys
from subprocess import CompletedProcess

import pytest


def asset(name, kind="compute.googleapis.com/Instance", location="us-east1-b", **fields):
    return {"name": name, "assetType": kind, "location": location, **fields}


def lines(text):
    return [" ".join(line.split()) for line in text.splitlines()]


def test_default_scope_has_common_types_without_result_limit_or_billing(cli, target_env, commands):
    commands.return_value.stdout = "[]"
    output = cli("resources").stdout
    assert "0 services, 0 resources" in output
    assert "gcp resources --all" in output
    commands.assert_called_once()
    *args, types = commands.call_args.args[0][1:]
    assert args == [
        "gcloud",
        "asset",
        "search-all-resources",
        "--scope=projects/sample-project",
        "--read-mask=assetType,displayName,name,location,state",
        "--format=json",
        "--quiet",
        "--page-size=500",
    ]
    assert types.startswith("--asset-types=")
    kinds = types.removeprefix("--asset-types=").split(",")
    assert {
        "compute.googleapis.com/Instance",
        "container.googleapis.com/Cluster",
        "sqladmin.googleapis.com/Instance",
        "run.googleapis.com/Service",
    }.issubset(kinds)
    assert not any(kind.endswith(("/Revision", "/Pod", "/Table", "/BackupRun")) for kind in kinds)


def test_summary_groups_by_location_includes_stopped_instances_and_sorts_names(
    cli, target_env, commands
):
    commands.return_value.stdout = json.dumps(
        [
            asset("instances/worker-123", displayName="worker", state="TERMINATED"),
            asset("mysql", "sqladmin.googleapis.com/Instance", "us-east1"),
            asset("api-2"),
            asset(
                "//compute.googleapis.com/projects/p/zones/us-east1-b/disks/data",
                "compute.googleapis.com/Disk",
            ),
            asset("api-3", location="us-east1-c"),
            asset("api-1"),
            asset("batch"),
        ]
    )
    assert lines(cli("resources").stdout) == [
        "Project sample-project",
        "",
        "RESOURCE COUNT LOCATION NAMES",
        "Compute Engine (compute)",
        "Disk 1 us-east1-b data",
        "Instance 4 us-east1-b api-1, api-2, batch, +1",
        "Instance 1 us-east1-c api-3",
        "Cloud SQL (sqladmin)",
        "Instance 1 us-east1 mysql",
        "",
        "2 services, 7 resources",
    ]


def test_all_includes_unfamiliar_services_and_missing_locations(cli, target_env, commands):
    commands.return_value.stdout = json.dumps(
        [
            {"assetType": "apps.k8s.io/Deployment", "name": "web"},
            asset("v1", "run.googleapis.com/Revision", "us-east1"),
            asset("zones/public", "dns.googleapis.com/ManagedZone", "global"),
        ]
    )
    assert lines(cli("resources", "--all").stdout) == [
        "Project sample-project",
        "",
        "RESOURCE COUNT LOCATION NAMES",
        "apps.k8s.io",
        "Deployment 1 - web",
        "dns",
        "ManagedZone 1 global public",
        "Cloud Run (run)",
        "Revision 1 us-east1 v1",
        "",
        "3 services, 3 resources",
    ]
    args = commands.call_args.args[0][1:]
    assert "--page-size=500" in args
    assert not any(arg.startswith("--asset-types=") for arg in args)


def test_service_lists_every_matching_resource_with_location_and_state(cli, target_env, commands):
    commands.return_value.stdout = json.dumps(
        [
            asset("web", state="RUNNING"),
            asset("api", state="RUNNING"),
            asset("db", state="TERMINATED"),
            asset("batch"),
            asset("allow-https", "compute.googleapis.com/Firewall", "global"),
        ]
    )
    assert lines(cli("resources", "--service=compute").stdout) == [
        "Project sample-project",
        "",
        "TYPE NAME LOCATION STATE",
        "Firewall allow-https global -",
        "Instance api us-east1-b RUNNING",
        "Instance batch us-east1-b -",
        "Instance db us-east1-b TERMINATED",
        "Instance web us-east1-b RUNNING",
    ]
    assert r"--asset-types=^compute\.googleapis\.com/.*" in commands.call_args.args[0]


def test_service_domain_disambiguates_names_across_namespaces(cli, target_env, commands):
    names = [f"namespaces/{ns}/deployments/web" for ns in ("production", "staging")]
    commands.return_value.stdout = json.dumps(
        [asset(name, "apps.k8s.io/Deployment", displayName="web") for name in names]
    )
    output = cli("resources", "--service", "apps.k8s.io").stdout
    assert r"--asset-types=^apps\.k8s\.io/.*" in commands.call_args.args[0]
    assert all(name in output for name in names)


def test_empty_service(cli, target_env, commands):
    commands.return_value.stdout = "[]"
    assert "No resources found for run." in cli("resources", "--service", "run").stdout


@pytest.mark.parametrize(
    "args", [("--all", "--service=run"), ("--service=",), ("--service=.*",), ("--service",)]
)
def test_invalid_input_stops_before_search(cli, target_env, commands, args):
    cli("resources", *args, code=2)
    commands.assert_not_called()


def test_no_project_stops_before_search(cli, commands):
    assert "gcp use" in cli("resources", code=2).stderr
    commands.assert_not_called()


@pytest.mark.parametrize("error", ["PERMISSION_DENIED", "SERVICE_DISABLED"])
def test_failed_search_never_prints_partial_report(cli, target_env, commands, error):
    def fail(args, **kwargs):
        print(error, file=sys.stderr)
        return CompletedProcess(args, 3, json.dumps([asset("incomplete")]))

    commands.side_effect = fail
    result = cli("resources", code=3)
    assert result.stdout == ""
    assert result.stderr.strip() == error
