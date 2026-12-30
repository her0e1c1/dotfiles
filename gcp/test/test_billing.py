import stat
import sys
from subprocess import PIPE, CompletedProcess

import pytest

from gcp_cli.runner import ROOT

ACCOUNT = "ABC123-456DEF-789ABC"
CONSOLE = f"https://console.cloud.google.com/billing/{ACCOUNT}/export"
EXPORT = "gcp_billing_export_resource_v1_ABC123_456DEF_789ABC"
TABLE = f"billing-admin.billing.{EXPORT}"
PROJECT = "GOOGLE_CLOUD_PROJECT=sample-project\n"
LOCATION = "DEFAULT_LOCATION=asia-northeast1\n"
LOOKUP = (
    ROOT / "run.sh",
    "gcloud",
    "billing",
    "projects",
    "describe",
    "sample-project",
    "--format=value(billingAccountName)",
)


@pytest.fixture
def billed(target_env):
    target_env.write_text(f"{PROJECT}BILLING_TABLE={TABLE}\n")
    return target_env


def test_billing_queries_one_table_with_parameters(cli, commands, billed):
    def query(*args, **kwargs):
        print("| cost | currency | service | resource |", file=kwargs.get("stdout"))
        return CompletedProcess(args, 0)

    commands.side_effect = query
    result = cli("billing", "--month=2026-11", "--limit=5")
    assert result.output == "| cost | currency | service | resource |\n"
    commands.assert_called_once()
    *args, sql = commands.call_args.args[0]
    assert args == [
        ROOT / "run.sh",
        "bq",
        "--project_id=sample-project",
        "--format=pretty",
        "query",
        "--use_legacy_sql=false",
        "--max_rows=5",
        "--parameter=project::sample-project",
        "--parameter=month::202611",
        "--parameter=limit:INT64:5",
    ]
    assert f"FROM `{TABLE}`" in sql
    assert "project.id = @project" in sql and "LIMIT @limit" in sql
    assert "sample-project" not in sql and "2026" not in sql
    assert "UNNEST(credits)" in sql and "ORDER BY cost DESC" in sql


def test_billing_defaults_to_current_pacific_month_and_fifty_resources(cli, commands, billed):
    cli("billing", env={"BILLING_TABLE": "wrong", "CLOUDSDK_CORE_PROJECT": "other"})
    *args, sql = commands.call_args.args[0]
    assert "--project_id=other" in args and "--parameter=project::other" in args
    assert "--parameter=month::" in args
    assert "--max_rows=50" in args and "--parameter=limit:INT64:50" in args
    assert "CURRENT_DATE('America/Los_Angeles')" in sql
    assert f"FROM `{TABLE}`" in sql


def test_billing_preserves_query_error_and_suggests_export_and_access_checks(cli, commands, billed):
    def failure(*args, **kwargs):
        print("BigQuery error", file=sys.stderr)
        return CompletedProcess(args, 3)

    commands.side_effect = failure
    result = cli("billing", code=3)
    assert not result.stdout
    assert "BigQuery error" in result.stderr
    assert "Detailed usage cost to billing-admin.billing" in result.stderr
    assert f"read {TABLE}" in result.stderr


def test_billing_requires_target_project_and_table(cli, target_env, commands):
    result = cli("billing", env={"BILLING_TABLE": TABLE}, code=2)
    assert "BILLING_TABLE is required. Run gcp setup billing" in result.stderr
    target_env.write_text(f"BILLING_TABLE={TABLE}\n")
    assert "GOOGLE_CLOUD_PROJECT" in cli("billing", code=2).stderr
    commands.assert_not_called()


@pytest.mark.parametrize(
    "table",
    [
        "a.b.gcp_billing_export_v1_0A1B2C_3D4E5F_6A7B8C",
        "a.b.gcp_billing_export_resource_v1_x` WHERE TRUE --",
        "gcp_billing_export_resource_v1_x",
    ],
)
def test_billing_rejects_non_detailed_or_unsafe_tables(cli, target_env, commands, table):
    target_env.write_text(f"{PROJECT}BILLING_TABLE={table}\n")
    cli("billing", code=2)
    commands.assert_not_called()


@pytest.mark.parametrize(
    "option",
    [
        "--month=2026-13",
        "--month=202611",
        "--month=2026-1",
        "--limit=0",
        "--limit=-1",
        "--limit=ten",
        "--limit=1000000",
        "--project=other",
        "--format=json",
    ],
)
def test_billing_validates_options_before_query(cli, commands, billed, option):
    cli("billing", option, code=2)
    commands.assert_not_called()


def test_resources_enables_only_asset_api_in_selected_project(cli, commands, billed):
    original = billed.read_bytes()
    cli("setup", "resources", env={"CLOUDSDK_CORE_PROJECT": "other-project"})
    commands.assert_called_once()
    assert commands.call_args.args[0] == (
        ROOT / "run.sh",
        "gcloud",
        "services",
        "enable",
        "cloudasset.googleapis.com",
        "--project=sample-project",
    )
    assert "CLOUDSDK_CORE_PROJECT" not in commands.call_args.kwargs["env"]
    assert billed.read_bytes() == original


def test_resources_preserves_failure_status(cli, commands, target_env):
    commands.return_value.returncode = 3
    cli("setup", "resources", code=3)


@pytest.mark.parametrize("service", ["resources", "billing"])
def test_setup_requires_a_selected_target(cli, commands, service):
    cli("setup", service, code=2, env={"CLOUDSDK_CORE_PROJECT": "other-project"})
    commands.assert_not_called()


@pytest.mark.parametrize(
    "args",
    [
        ("resources", "--dataset", "costs"),
        ("resources", "--dataset", ""),
        ("resources", "--create"),
        ("resources", "EU"),
        ("billing", "--dataset", ""),
        ("billing", "--dataset", "invalid.name.extra"),
        ("billing", "EU"),
        ("billing", "--create"),
        ("billing", "--create-location"),
        ("billing", "--create-location", "EU"),
    ],
)
def test_setup_rejects_invalid_and_irrelevant_options_before_cloud_calls(
    cli, commands, target_env, args
):
    target_env.write_text(PROJECT + LOCATION)
    cli("setup", *args, code=2)
    commands.assert_not_called()


def test_setup_billing_uses_the_target_location_and_is_idempotent(cli, commands, target_env):
    target_env.write_text(PROJECT + LOCATION)
    commands.return_value.stdout = f"billingAccounts/{ACCOUNT}\n"
    for _ in range(2):
        commands.reset_mock()
        result = cli(
            "setup",
            "billing",
            env={"CLOUDSDK_CORE_PROJECT": "other-project", "DEFAULT_LOCATION": "US"},
        )
        lookup, create = commands.call_args_list
        assert lookup.args[0] == LOOKUP and lookup.kwargs["stdout"] == PIPE
        assert create.args[0] == (
            ROOT / "run.sh",
            "bq",
            "--location=asia-northeast1",
            "mk",
            "--dataset",
            "--force",
            "sample-project:billing",
        )
        assert all("CLOUDSDK_CORE_PROJECT" not in call.kwargs["env"] for call in (lookup, create))
        assert (
            CONSOLE in result.stderr
            and "Detailed usage cost for sample-project.billing" in result.stderr
        )
        assert "run gcp billing" in result.stdout
        assert (
            target_env.read_text()
            == PROJECT + LOCATION + f"BILLING_TABLE=sample-project.billing.{EXPORT}\n"
        )
        assert stat.S_IMODE(target_env.stat().st_mode) == 0o600


def test_setup_billing_supports_central_datasets_and_preserves_unrelated_lines(
    cli, commands, target_env
):
    original = (
        PROJECT
        + "DEFAULT_LOCATION=EU\nBILLING_TABLE=old\nexport BILLING_TABLE = older\nMYSQL_PWD=a=b"
    )
    target_env.write_text(original)
    commands.return_value.stdout = f"billingAccounts/{ACCOUNT}"
    result = cli("setup", "billing", "--dataset", "admin-project.costs")
    assert (
        CONSOLE in result.stderr and "Detailed usage cost for admin-project.costs" in result.stderr
    )
    assert "a=b" not in result.output
    lookup, create = commands.call_args_list
    assert lookup.args[0] == LOOKUP
    assert create.args[0] == (
        ROOT / "run.sh",
        "bq",
        "--location=EU",
        "mk",
        "--dataset",
        "--force",
        "admin-project:costs",
    )
    assert (
        target_env.read_text()
        == PROJECT
        + f"DEFAULT_LOCATION=EU\nMYSQL_PWD=a=b\nBILLING_TABLE=admin-project.costs.{EXPORT}\n"
    )


def test_setup_dataset_failure_preserves_existing_file_and_shows_diagnostic(
    cli, commands, target_env
):
    original = PROJECT + LOCATION + "BILLING_TABLE=old\n"
    target_env.write_text(original)

    def run(args, **kwargs):
        if args == LOOKUP:
            return CompletedProcess(args, 0, f"billingAccounts/{ACCOUNT}")
        print("bq output", file=kwargs["stdout"])
        return CompletedProcess(args, 3)

    commands.side_effect = run
    result = cli("setup", "billing", code=3)
    assert CONSOLE in result.stderr and "bq output" in result.stderr
    assert target_env.read_text() == original


@pytest.mark.parametrize("account", ["", "billingAccounts/invalid"])
def test_setup_stops_without_a_valid_billing_account(cli, commands, target_env, account):
    target_env.write_text(PROJECT + LOCATION)
    commands.return_value.stdout = account
    result = cli("setup", "billing", code=1)
    assert "console.cloud.google.com" not in result.output
    commands.assert_called_once()
    assert commands.call_args.args[0] == LOOKUP
    assert target_env.read_text() == PROJECT + LOCATION


@pytest.mark.parametrize("extra", ["", "DEFAULT_LOCATION=\n"])
def test_setup_billing_requires_location_in_file(cli, commands, target_env, extra):
    target_env.write_text(PROJECT + extra)
    result = cli("setup", "billing", env={"DEFAULT_LOCATION": "US"}, code=2)
    assert "DEFAULT_LOCATION" in result.stderr and "gcp target edit" in result.stderr
    assert ".config/gcp/dev.env" in result.stderr
    assert target_env.read_text() == PROJECT + extra
    commands.assert_not_called()
