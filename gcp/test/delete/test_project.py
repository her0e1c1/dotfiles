import pytest

PROJECT = "projects describe demo-project --account=user@example.com --format=value(projectId,projectNumber,lifecycleState,name)"
DETAILS = "demo-project\t123456789\tACTIVE\tDemo Project"
REMOVE = "projects delete demo-project --account=user@example.com --quiet"
NETWORK_PATH = "/projects/demo-project/global/networks/default"
NETWORK = "https://www.googleapis.com/compute/v1" + NETWORK_PATH
NETWORK_DETAILS = f"{NETWORK}\tTrue\t"


@pytest.fixture
def vpc(cloud):
    flags = cloud.scope
    commands = {
        "network": f"compute networks describe default {flags} --format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())",
        "xpn": f"compute project-info describe {flags} --format=value(xpnProjectStatus)",
        "instances": f"compute instances list {flags} --flatten=networkInterfaces[] --filter=networkInterfaces.network~{NETWORK_PATH}$ --format=value(name)",
        "rules": f"compute firewall-rules list {flags} --filter=network~{NETWORK_PATH}$ --format=value(name)",
    }
    cloud.responses.update(
        {
            commands["network"]: NETWORK_DETAILS,
            commands["xpn"]: "UNSPECIFIED_XPN_PROJECT_STATUS",
            commands["instances"]: "",
            commands["rules"]: "default-allow-icmp\ndefault-allow-ssh",
            PROJECT: DETAILS,
        }
    )
    return commands


@pytest.mark.parametrize("name", ["Demo Project", ""])
def test_project_preview(cloud, monkeypatch, name):
    monkeypatch.setenv("GCP_TARGET", "prod")
    cloud.responses[PROJECT] = f"demo-project\t123456789\tACTIVE\t{name}"
    output = cloud.invoke("project")
    assert "Target: prod   Account: user@example.com" in output
    assert (
        f"Project ID: demo-project   Name: {name or '(unnamed)'}   Number: 123456789   State: ACTIVE"
        in output
    )
    assert "Dry run. Nothing deleted." in output


@pytest.mark.parametrize(
    "details",
    ["", "other-project\t123\tACTIVE\tOther", "demo-project\t123\tDELETE_REQUESTED\tDemo"],
)
def test_project_verification_before_prompt(cloud, details):
    cloud.responses[PROJECT] = details
    cloud.invoke("project", answers=[], code=1)
    assert not cloud.prompts


@pytest.mark.parametrize("failure,code", [(None, 0), (PROJECT, 3), (REMOVE, 7)])
def test_project_delete_after_both_confirmations_preserves_status(cloud, failure, code):
    cloud.responses[PROJECT] = DETAILS
    cloud.failures[failure] = code
    cloud.invoke("project", answers=["demo-project", "Y"], code=code)
    if failure == PROJECT:
        assert not cloud.prompts
        assert not cloud.deletes
    else:
        assert cloud.prompts == [
            "Type the project ID to continue: ",
            "Delete project demo-project? [y/N] ",
        ]
        assert cloud.deletes == [REMOVE]


@pytest.mark.parametrize("task", ["project", "default-network"])
@pytest.mark.parametrize(
    "project_id", ["", "dev", "123456789", "wrong-project", "demo-project ", " demo-project", "*"]
)
def test_only_exact_project_id_allows_final_prompt(cloud, vpc, task, project_id):
    output = cloud.invoke(task, answers=[project_id], code=1)
    assert "Project ID did not match" in output and "[y/N]" not in output
    assert not cloud.deletes


@pytest.mark.parametrize("task", ["project", "default-network"])
@pytest.mark.parametrize("answer", ["", "n", "N", "yes", " y"])
def test_only_y_or_uppercase_y_confirms(cloud, vpc, task, answer):
    output = cloud.invoke(task, answers=["demo-project", answer], code=1)
    assert "Cancelled. Nothing deleted." in output
    assert len(cloud.prompts) == 2
    assert not cloud.deletes


def test_vpc_preview(cloud, vpc, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "prod")
    output = cloud.invoke("default-network")
    assert "Target: prod   Project: demo-project   Account: user@example.com" in output
    assert f"Network: {NETWORK}" in output
    assert "Firewall rules: default-allow-icmp default-allow-ssh" in output
    assert "automatically created subnets" in output
    assert "Dry run. Nothing deleted." in output


@pytest.mark.parametrize("stage", ["network", "xpn", "instances", "rules"])
def test_vpc_lookup_failures_stop_before_prompt(cloud, vpc, stage):
    cloud.failures[vpc[stage]] = 4
    cloud.diagnostics[vpc["instances"]] = "zones/europe-west1-b is unreachable"
    output = cloud.invoke("default-network", answers=[], code=4)
    if stage == "instances":
        assert "zones/europe-west1-b is unreachable" in output
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize(
    "stage,value,error",
    [
        ("network", "\tTrue\t", "Could not verify"),
        ("network", NETWORK_DETAILS.replace("demo-project", "other-project"), "Could not verify"),
        ("network", f"{NETWORK}-other\tTrue\t", "Could not verify"),
        ("network", f"{NETWORK}\tFalse\t", "not in auto mode"),
        ("network", NETWORK_DETAILS + "peer-a", "peer-a"),
        ("xpn", "HOST", "Shared VPC host project"),
        ("instances", "vm-a", "vm-a"),
        ("rules", "default-allow-icmp\ndefault-allow-ssh-extra", "default-allow-ssh-extra"),
    ],
)
def test_unverified_or_custom_vpc_blocks_deletion(cloud, vpc, stage, value, error):
    cloud.responses[vpc[stage]] = value
    assert error in cloud.invoke("default-network", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes


@pytest.mark.parametrize("failure,code", [(None, 0), ("rules", 6), ("network", 7)])
def test_deletes_only_listed_rules_before_network(cloud, vpc, monkeypatch, failure, code):
    monkeypatch.setenv("GCP_TARGET", "staging")
    rules = "default-allow-icmp default-allow-ssh default-allow-internal default-allow-rdp"
    cloud.responses[vpc["rules"]] = rules.replace(" ", "\n")
    remove_rules = f"compute firewall-rules delete {rules} {cloud.scope}"
    remove_network = f"compute networks delete default {cloud.scope}"
    if failure:
        cloud.failures[remove_rules if failure == "rules" else remove_network] = code
    output = cloud.invoke("default-network", answers=["demo-project", "y"], code=code)
    assert "will not be restored" in output
    assert "default network in demo-project? [y/N]" in output
    assert cloud.deletes == (
        [remove_rules] if failure == "rules" else [remove_rules, remove_network]
    )


def test_vpc_with_no_rules(cloud, vpc):
    cloud.responses[vpc["rules"]] = ""
    assert "Firewall rules: (none)" in cloud.invoke(
        "default-network", answers=["demo-project", "Y"]
    )
    assert cloud.deletes == [f"compute networks delete default {cloud.scope}"]


@pytest.mark.parametrize("stage", ["instances", "rules"])
def test_partial_vpc_listing_blocks_confirmation(cloud, vpc, stage):
    cloud.diagnostics[vpc[stage]] = "WARNING: Listing incomplete.\n"
    assert "listing may be incomplete" in cloud.invoke("default-network", answers=[], code=1)
    assert not cloud.prompts and not cloud.deletes
