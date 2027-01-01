import pytest

from gcp_cli.commands.billing import show_costs
from gcp_cli.runner import handle_errors

TABLE = "billing-admin.billing.gcp_billing_export_resource_v1_0A1B2C_3D4E5F_6A7B8C"
SHOW = ("bq", "--format=json", "show")
QUERY = ("bq", "--project_id=sample-project")


def costs(*args):
    try:
        with handle_errors():
            show_costs(*args)
    except SystemExit as error:
        return error.code
    return 0


def queries(fake_cloud):
    return [call for call in fake_cloud.calls if call[:2] == QUERY[:2]]


def target(fake_cloud, project="sample-project", table=TABLE):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT=project, BILLING_TABLE=table)


@pytest.fixture(autouse=True)
def prepare(fake_cloud):
    target(fake_cloud)
    fake_cloud.reply(*SHOW, stdout="{}")
    fake_cloud.reply("bq", stdout="| cost | currency | service | resource |\n")


def test_billing_runs_one_query_in_the_target_s_project_and_prints_its_table(
    fake_cloud, capsys
):
    assert costs("2026-11", "5") == 0
    captured = capsys.readouterr()
    assert captured.out == "| cost | currency | service | resource |\n"
    assert not captured.err
    assert fake_cloud.calls[1] == (
        *SHOW,
        "billing-admin:billing.gcp_billing_export_resource_v1_0A1B2C_3D4E5F_6A7B8C",
    )
    (query,) = queries(fake_cloud)
    assert query[:-1] == (
        *QUERY,
        "--format=pretty",
        "query",
        "--use_legacy_sql=false",
        "--max_rows=5",
        "--parameter=project::sample-project",
        "--parameter=month::202611",
        "--parameter=limit:INT64:5",
    )


def test_billing_defaults_to_the_current_invoice_month_and_50_resources(fake_cloud):
    costs()
    (query,) = queries(fake_cloud)
    assert "--parameter=month::" in query
    assert "--parameter=limit:INT64:50" in query
    assert "--max_rows=50" in query


def test_billing_reads_the_export_table_and_takes_every_other_value_as_a_parameter(
    fake_cloud,
):
    costs("2026-11")
    sql = queries(fake_cloud)[0][-1]
    assert f"FROM `{TABLE}`" in sql
    assert "project.id = @project" in sql
    assert "LIMIT @limit" in sql
    assert "sample-project" not in sql
    assert "2026" not in sql


def test_billing_preserves_the_query_error_and_exit_code_and_suggests_checking_the_export_and_access(
    fake_cloud, capsys
):
    fake_cloud.reply(*QUERY, code=3, stderr="BigQuery error\n")
    assert costs() == 3
    captured = capsys.readouterr()
    assert not captured.out
    assert "BigQuery error" in captured.err.splitlines()
    assert "Detailed usage cost to billing-admin.billing" in captured.err
    assert f"read {TABLE}" in captured.err


def test_billing_without_a_table_says_how_to_set_it_and_runs_no_query(
    fake_cloud, capsys
):
    target(fake_cloud, table="")
    assert costs() == 2
    assert "BILLING_TABLE is required. Run gcp setup billing" in capsys.readouterr().err
    target(fake_cloud, project="")
    assert costs() == 2
    assert [call[0] for call in fake_cloud.calls] == ["printenv", "printenv"]


def test_billing_rejects_a_table_month_or_limit_that_is_not_valid_and_runs_no_query(
    fake_cloud,
):
    for table in [
        "a.b.gcp_billing_export_v1_0A1B2C_3D4E5F_6A7B8C",
        "a.b.gcp_billing_export_resource_v1_x` WHERE TRUE --",
        "gcp_billing_export_resource_v1_x",
    ]:
        target(fake_cloud, table=table)
        assert costs() == 2
    target(fake_cloud)
    for args in [
        ("2026-13",),
        ("202611",),
        ("2026-1",),
        ("2026-11", "0"),
        ("2026-11", "-1"),
        ("2026-11", "ten"),
        ("2026-11", "1000000"),
    ]:
        assert costs(*args) == 2
    assert {call[0] for call in fake_cloud.calls} == {"printenv"}


def test_missing_export_shows_console_and_skips_query(fake_cloud, capsys):
    fake_cloud.reply(*SHOW, code=4, stderr="Not found: Table admin:billing.test")
    assert costs() == 1
    err = capsys.readouterr().err
    assert "Detailed usage cost for billing-admin.billing" in err
    assert "https://console.cloud.google.com/billing/0A1B2C-3D4E5F-6A7B8C/export" in err
    assert "wait for the first export" in err
    assert not queries(fake_cloud)


def test_export_access_error_is_not_reported_as_pending(fake_cloud, capsys):
    fake_cloud.reply(*SHOW, code=4, stderr="Access Denied")
    assert costs() == 4
    err = capsys.readouterr().err
    assert "Access Denied" in err
    assert "wait for the first export" not in err
    assert not queries(fake_cloud)
