import os
from pathlib import Path

import pytest

from ..support import assert_ordered, deletions, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv("ACCOUNT", "user@example.com")
    monkeypatch.setenv(
        "SCOPE", f"--project=demo-project --account={os.environ['ACCOUNT']} --quiet"
    )
    monkeypatch.setenv("NETWORK_PATH", "/projects/demo-project/global/networks/default")
    monkeypatch.setenv(
        "NETWORK", f"https://www.googleapis.com/compute/v1{os.environ['NETWORK_PATH']}"
    )
    monkeypatch.setenv("DETAILS", os.environ["NETWORK"] + "\tTrue\t")
    monkeypatch.setenv("RULES", "default-allow-icmp\ndefault-allow-ssh")
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT" ;;
  "compute networks describe default $SCOPE --format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())")
    echo "$DETAILS"
    exit "${DESCRIBE_STATUS:-0}"
    ;;
  "compute project-info describe $SCOPE --format=value(xpnProjectStatus)")
    echo "${XPN_STATUS:-}"
    exit "${PROJECT_STATUS:-0}"
    ;;
  "compute instances list $SCOPE --flatten=networkInterfaces[] --filter=networkInterfaces.network~$NETWORK_PATH$ --format=value(name)")
    echo "${INSTANCES:-}"
    if [[ ${UNREACHABLE_ZONE:-} ]]; then
      echo "WARNING: $UNREACHABLE_ZONE is unreachable" >&2
      [[ ${CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR:-} != false ]] || exit 1
    fi
    exit "${INSTANCES_STATUS:-0}"
    ;;
  "compute firewall-rules list $SCOPE --filter=network~$NETWORK_PATH$ --format=value(name)")
    echo "$RULES"
    exit "${LIST_STATUS:-0}"
    ;;
  "compute firewall-rules delete "*) exit "${RULE_STATUS:-0}" ;;
  "compute networks delete default $SCOPE") exit "${NETWORK_STATUS:-0}" ;;
  *) exit 64 ;;
esac
""",
    )


def test_default_network_enforces_opt_in_target_terminal_and_project_id_before_any_request():
    result = run("bash", "delete/default-network.sh", code=1, DELETE_ENABLED="OFF")
    assert "DELETE_ENABLED=ON" in result.stdout
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        GCP_TARGET="",
    )
    assert "No target selected" in output
    result = run(
        "bash",
        "delete/default-network.sh",
        "--execute",
        code=1,
        stdin="demo-project\ny\n",
    )
    assert "interactive terminal" in result.stdout
    run("bash", "delete/default-network.sh", code=1, CLOUDSDK_CORE_PROJECT="123456789")
    run("bash", "delete/default-network.sh", "other-network", code=1)
    assert not Path(os.environ["CALLS"]).exists()


def test_preview_identifies_the_account_default_vpc_automatic_subnets_and_remaining_firewall_rules():
    result = run("bash", "delete/default-network.sh", GCP_TARGET="prod")
    assert (
        "Target: prod   Project: demo-project   Account: user@example.com"
        in result.stdout
    )
    assert_ordered(
        result.stdout,
        f"Network: {os.environ['NETWORK']}",
        "Firewall rules: default-allow-icmp default-allow-ssh",
    )
    assert_ordered(
        result.stdout, "automatically created subnets", "Dry run. Nothing deleted."
    )
    assert "Type the project ID" not in result.stdout
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_an_absent_account_failed_lookup_or_mismatched_network_stops_before_confirmation():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        ACCOUNT="",
    )
    assert "No active account" in output
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=3,
        DESCRIBE_STATUS="3",
    )
    for network in [
        "",
        os.environ["NETWORK"].replace("demo-project", "other-project"),
        f"{os.environ['NETWORK']}-other",
    ]:
        output = terminal(
            "bash",
            "delete/default-network.sh",
            "--execute",
            answers=["demo-project", "y"],
            code=1,
            DETAILS=network + "\tTrue\t",
        )
        assert "Could not verify" in output
    terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=4,
        INSTANCES_STATUS="4",
    )
    terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=5,
        LIST_STATUS="5",
    )
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=8,
        PROJECT_STATUS="8",
    )
    assert "Type the project ID" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_custom_mode_peering_a_vm_or_a_nonstandard_firewall_rule_prevents_even_partial_deletion():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        DETAILS=os.environ["NETWORK"] + "\tFalse\t",
    )
    assert "not in auto mode" in output
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        DETAILS=f"{os.environ['DETAILS']}peer-a",
    )
    assert "peer-a" in output
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        INSTANCES="vm-a",
    )
    assert "vm-a" in output
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        RULES=os.environ["RULES"] + "\ndefault-allow-ssh-extra",
    )
    assert "default-allow-ssh-extra" in output
    assert "Type the project ID" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_an_unreachable_zone_stops_before_confirmation_because_its_vms_cannot_be_checked():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        UNREACHABLE_ZONE="zones/europe-west1-b",
    )
    assert "europe-west1-b is unreachable" in output
    assert "Type the project ID" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_shared_vpc_host_project_is_refused_because_service_project_vms_are_not_listed():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        XPN_STATUS="HOST",
    )
    assert_ordered(output, "Shared VPC host project", "Nothing deleted.")
    assert "Type the project ID" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()
    run(
        "bash", "delete/default-network.sh", XPN_STATUS="UNSPECIFIED_XPN_PROJECT_STATUS"
    )


def test_neither_the_rules_nor_the_network_are_deleted_without_both_confirmations():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["wrong-project", "y"],
        code=1,
    )
    assert "Project ID did not match" in output
    assert "[y/N]" not in output
    for answer in ["", "n", "yes", " y"]:
        output = terminal(
            "bash",
            "delete/default-network.sh",
            "--execute",
            answers=["demo-project", answer],
            code=1,
        )
        assert_ordered(output, "[y/N]", "Cancelled. Nothing deleted.")
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_confirmation_deletes_only_the_listed_rules_then_the_default_network_under_the_displayed_identity():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        GCP_TARGET="staging",
        RULES=os.environ["RULES"] + "\ndefault-allow-internal\ndefault-allow-rdp",
    )
    assert_ordered(
        output,
        "will not be restored",
        "Type the project ID",
        "default network in demo-project? [y/N]",
    )
    assert (
        deletions()
        == f"compute firewall-rules delete default-allow-icmp default-allow-ssh default-allow-internal default-allow-rdp {os.environ['SCOPE']}\ncompute networks delete default {os.environ['SCOPE']}".splitlines()
    )


def test_when_all_default_firewall_rules_are_already_gone_only_the_network_is_deleted():
    output = terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "Y"],
        GCP_TARGET="stg",
        RULES="",
    )
    assert "Firewall rules: (none)" in output
    assert deletions() == [f"compute networks delete default {os.environ['SCOPE']}"]


def test_a_failed_firewall_deletion_stops_the_batch_and_a_network_deletion_failure_is_propagated():
    terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=6,
        RULE_STATUS="6",
    )
    assert deletions() == [
        f"compute firewall-rules delete default-allow-icmp default-allow-ssh {os.environ['SCOPE']}"
    ]
    terminal(
        "bash",
        "delete/default-network.sh",
        "--execute",
        answers=["demo-project", "y"],
        code=7,
        NETWORK_STATUS="7",
    )
