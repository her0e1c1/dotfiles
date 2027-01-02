import pytest

from gcp_cli.commands.delete import guard

from .fake import Reply
from .support import assert_ordered

SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")
PATH = "/projects/demo-project/global/networks/default"
NETWORK = f"https://www.googleapis.com/compute/v1{PATH}"
AUTH = (
    "gcloud",
    "auth",
    "list",
    "--filter=status:ACTIVE",
    "--format=value(account)",
)
DESCRIBE = (
    "gcloud",
    "compute",
    "networks",
    "describe",
    "default",
    *SCOPE,
    "--format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())",
)
XPN = (
    "gcloud",
    "compute",
    "project-info",
    "describe",
    *SCOPE,
    "--format=value(xpnProjectStatus)",
)
INSTANCES = (
    "env",
    "CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR=false",
    "gcloud",
    "compute",
    "instances",
    "list",
    *SCOPE,
    "--flatten=networkInterfaces[]",
    f"--filter=networkInterfaces.network~{PATH}$",
    "--format=value(name)",
)
RULES = (
    "gcloud",
    "compute",
    "firewall-rules",
    "list",
    *SCOPE,
    f"--filter=network~{PATH}$",
    "--format=value(name)",
)
RULE_DELETE = ("gcloud", "compute", "firewall-rules", "delete")
NETWORK_DELETE = ("gcloud", "compute", "networks", "delete", "default", *SCOPE)
LOOKUPS = [("printenv", "-0"), AUTH, DESCRIBE, XPN, INSTANCES, RULES]
ID_PROMPT = "Type the project ID to continue: "
FINAL_PROMPT = (
    "Delete the listed firewall rules and default network in demo-project? [y/N] "
)


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch, prompts):
    monkeypatch.setenv("GCP_TARGET", "dev")
    for name in ("dev", "prod", "staging", "stg"):
        write_target(name, DELETE_ENABLED="ON")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(*DESCRIBE, stdout=f"{NETWORK}\tTrue\t\n")
    fake_cloud.reply(*XPN, stdout="\n")
    fake_cloud.reply(*INSTANCES, stdout="\n")
    fake_cloud.reply(*RULES, stdout="default-allow-icmp\ndefault-allow-ssh\n")
    fake_cloud.reply(*RULE_DELETE)
    fake_cloud.reply(*NETWORK_DELETE)
    ask = guard.ask
    monkeypatch.setattr(
        guard, "ask", lambda prompt: print(prompt, end="") or ask(prompt)
    )


@pytest.fixture
def execute(gcp, prompts):
    def run(*answers, code=0):
        prompts.answers = [f"{answer}\n".encode() for answer in answers]
        assert gcp("delete", "default-network", "--execute", tty=True) == code

    return run


def deletions(fake_cloud):
    return fake_cloud.commands("delete")


def test_disabled_deletion_stops_after_reading_the_container_settings(
    fake_cloud, gcp, capsys
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="OFF")
    assert gcp("delete", "default-network") == 1
    assert "DELETE_ENABLED=ON" in capsys.readouterr().err
    assert fake_cloud.calls == [("printenv", "-0")]


def test_without_a_target_the_delete_command_does_not_exist(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "")
    assert gcp("delete", "default-network", "--execute", tty=True) == 2
    assert "No such command 'delete'" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.calls


def test_execution_without_a_terminal_stops_before_any_request(fake_cloud, gcp, capsys):
    assert gcp("delete", "default-network", "--execute") == 1
    assert "interactive terminal" in capsys.readouterr().err
    assert not fake_cloud.calls


def test_a_project_number_instead_of_an_id_stops_before_any_gcloud_request(
    fake_cloud, gcp
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="123456789", DELETE_ENABLED="ON")
    assert gcp("delete", "default-network") == 1
    assert fake_cloud.calls == [("printenv", "-0")]


def test_another_network_name_is_rejected(fake_cloud, gcp):
    assert gcp("delete", "default-network", "other-network") == 2
    assert not fake_cloud.calls


def test_preview_identifies_the_account_default_vpc_automatic_subnets_and_remaining_firewall_rules(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "prod")
    assert gcp("delete", "default-network") == 0
    out = capsys.readouterr().out
    assert "Target: prod   Project: demo-project   Account: user@example.com" in out
    assert_ordered(
        out,
        f"Network: {NETWORK}",
        "Firewall rules: default-allow-icmp default-allow-ssh",
        "automatically created subnets",
        "Dry run. Nothing deleted.",
    )
    assert not prompts
    assert fake_cloud.calls == LOOKUPS


def test_an_absent_account_stops_before_confirmation(
    fake_cloud, execute, prompts, capsys
):
    fake_cloud.reply(*AUTH)
    execute("demo-project", "y", code=1)
    assert "No active account" in capsys.readouterr().err
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH]


@pytest.mark.parametrize(
    ("command", "code"), ((DESCRIBE, 3), (INSTANCES, 4), (RULES, 5), (XPN, 8))
)
def test_a_failed_lookup_stops_before_confirmation_with_its_exit_code(
    fake_cloud, execute, prompts, command, code
):
    fake_cloud.reply(*command, code=code)
    execute("demo-project", "y", code=code)
    assert not prompts
    assert not deletions(fake_cloud)


@pytest.mark.parametrize(
    "network",
    ("", NETWORK.replace("demo-project", "other-project"), f"{NETWORK}-other"),
)
def test_a_mismatched_network_stops_before_confirmation(
    fake_cloud, execute, prompts, capsys, network
):
    fake_cloud.reply(*DESCRIBE, stdout=f"{network}\tTrue\t\n")
    execute("demo-project", "y", code=1)
    assert "Could not verify" in capsys.readouterr().err
    assert not prompts
    assert not deletions(fake_cloud)


@pytest.mark.parametrize(
    "case",
    (
        (DESCRIBE, f"{NETWORK}\tFalse\t\n", "not in auto mode"),
        (DESCRIBE, f"{NETWORK}\tTrue\tpeer-a\n", "peer-a"),
        (INSTANCES, "vm-a\n", "vm-a"),
        (
            RULES,
            "default-allow-icmp\ndefault-allow-ssh\ndefault-allow-ssh-extra\n",
            "default-allow-ssh-extra",
        ),
    ),
)
def test_custom_mode_peering_a_vm_or_a_nonstandard_firewall_rule_prevents_even_partial_deletion(
    fake_cloud, execute, prompts, capsys, case
):
    command, stdout, message = case
    fake_cloud.reply(*command, stdout=stdout)
    execute("demo-project", "y", code=1)
    assert message in capsys.readouterr().err
    assert not prompts
    assert not deletions(fake_cloud)


def test_an_unreachable_zone_stops_before_confirmation_because_its_vms_cannot_be_checked(
    fake_cloud, execute, prompts, capsys
):
    fake_cloud.reply(
        *INSTANCES, stderr="WARNING: zones/europe-west1-b is unreachable\n", code=1
    )
    execute("demo-project", "y", code=1)
    assert "europe-west1-b is unreachable" in capsys.readouterr().err
    assert not prompts
    assert not deletions(fake_cloud)


def test_a_shared_vpc_host_project_is_refused_because_service_project_vms_are_not_listed(
    fake_cloud, execute, prompts, capsys
):
    fake_cloud.reply(*XPN, stdout="HOST\n")
    execute("demo-project", "y", code=1)
    assert_ordered(
        capsys.readouterr().err, "Shared VPC host project", "Nothing deleted."
    )
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH, DESCRIBE, XPN]


def test_a_project_that_is_not_a_shared_vpc_host_can_be_previewed(fake_cloud, gcp):
    fake_cloud.reply(*XPN, stdout="UNSPECIFIED_XPN_PROJECT_STATUS\n")
    assert gcp("delete", "default-network") == 0
    assert fake_cloud.calls == LOOKUPS


def test_a_wrong_project_id_stops_before_the_final_prompt(
    fake_cloud, execute, prompts, capsys
):
    execute("wrong-project", "y", code=1)
    assert "Project ID did not match" in capsys.readouterr().err
    assert prompts == [ID_PROMPT]
    assert not deletions(fake_cloud)


@pytest.mark.parametrize("answer", ("", "n", "yes", " y"))
def test_anything_but_y_at_the_final_prompt_cancels(
    fake_cloud, execute, prompts, capsys, answer
):
    execute("demo-project", answer, code=1)
    assert prompts == [ID_PROMPT, FINAL_PROMPT]
    assert "Cancelled. Nothing deleted." in capsys.readouterr().err
    assert not deletions(fake_cloud)


def test_confirmation_deletes_only_the_listed_rules_then_the_default_network_under_the_displayed_identity(
    fake_cloud, execute, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "staging")
    fake_cloud.reply(
        *RULES,
        stdout="default-allow-icmp\ndefault-allow-ssh\ndefault-allow-internal\ndefault-allow-rdp\n",
    )
    execute("demo-project", "y")
    assert_ordered(
        capsys.readouterr().out, "will not be restored", ID_PROMPT, FINAL_PROMPT
    )
    assert fake_cloud.calls[len(LOOKUPS) :] == [
        ("printenv", "-0"),
        AUTH,
        (
            *RULE_DELETE,
            "default-allow-icmp",
            "default-allow-ssh",
            "default-allow-internal",
            "default-allow-rdp",
            *SCOPE,
        ),
        NETWORK_DELETE,
    ]


def test_a_changed_account_after_confirmation_deletes_nothing(
    fake_cloud, execute, prompts, capsys
):
    accounts = iter(("user@example.com\n", "other@example.com\n"))
    fake_cloud.on(*AUTH, handler=lambda args, options: Reply(next(accounts)))
    execute("demo-project", "y", code=1)
    assert "The target or account changed" in capsys.readouterr().err
    assert not deletions(fake_cloud)


def test_when_all_default_firewall_rules_are_already_gone_only_the_network_is_deleted(
    fake_cloud, execute, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "stg")
    fake_cloud.reply(*RULES)
    execute("demo-project", "Y")
    assert "Firewall rules: (none)" in capsys.readouterr().out
    assert deletions(fake_cloud) == [NETWORK_DELETE]


def test_a_failed_firewall_deletion_stops_before_the_network(fake_cloud, execute):
    fake_cloud.reply(*RULE_DELETE, code=6)
    execute("demo-project", "y", code=6)
    assert deletions(fake_cloud) == [
        (*RULE_DELETE, "default-allow-icmp", "default-allow-ssh", *SCOPE)
    ]


def test_a_network_deletion_failure_is_propagated(fake_cloud, execute):
    fake_cloud.reply(*NETWORK_DELETE, code=7)
    execute("demo-project", "y", code=7)
    assert deletions(fake_cloud)[-1] == NETWORK_DELETE
