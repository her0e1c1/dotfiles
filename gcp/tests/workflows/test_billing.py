import os
from pathlib import Path

import pytest

from ..support import run, stub, workflow


def query():
    return Path(os.environ["CALLS"]).read_text().split("\n\n", 1)[1]


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud-config")
    monkeypatch.setenv("STUB_PROJECT", "sample-project")
    monkeypatch.setenv(
        "STUB_BILLING_TABLE",
        "billing-admin.billing.gcp_billing_export_resource_v1_0A1B2C_3D4E5F_6A7B8C",
    )
    Path(os.environ["CALLS"]).touch()
    stub(
        tmp_path / "bq",
        r"""#!/usr/bin/env bash
if [[ $1 == show ]]; then
  if [[ -n $SHOW_ERROR ]]; then
    echo "$SHOW_ERROR" >&2
    exit 4
  fi
  exit 0
fi
printf '%s\n' "$@" >>"$CALLS"
if [[ ${BQ_EXIT:-0} != 0 ]]; then
  echo "BigQuery error" >&2
  exit "$BQ_EXIT"
fi
echo "| cost | currency | service | resource |"
""",
    )


def test_billing_runs_one_query_in_the_target_s_project_and_prints_its_table():
    result = run(
        *workflow("billing.show_costs", "2026-11", "5"),
        separate=True,
    )
    assert result.stdout == "| cost | currency | service | resource |"
    assert not result.stderr
    assert (
        Path(os.environ["CALLS"]).read_text().split("\n\n")[0]
        == r"""--project_id=sample-project
--format=pretty
query
--use_legacy_sql=false
--max_rows=5
--parameter=project::sample-project
--parameter=month::202611
--parameter=limit:INT64:5"""
    )


def test_billing_defaults_to_the_current_invoice_month_and_50_resources():
    run(*workflow("billing.show_costs"), separate=True)
    assert "--parameter=month::" in Path(os.environ["CALLS"]).read_text().splitlines()
    assert (
        "--parameter=limit:INT64:50"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert "--max_rows=50" in Path(os.environ["CALLS"]).read_text().splitlines()


def test_billing_reads_the_export_table_and_takes_every_other_value_as_a_parameter():
    run(*workflow("billing.show_costs", "2026-11"))
    assert f"FROM `{os.environ['STUB_BILLING_TABLE']}`" in query()
    assert "project.id = @project" in query()
    assert "LIMIT @limit" in query()
    assert "sample-project" not in query()
    assert "2026" not in query()


def test_billing_preserves_the_query_error_and_exit_code_and_suggests_checking_the_export_and_access():
    result = run(*workflow("billing.show_costs"), code=3, separate=True, BQ_EXIT="3")
    assert not result.stdout
    assert "BigQuery error" in result.stderr.splitlines()
    assert "Detailed usage cost to billing-admin.billing" in result.stderr
    assert f"read {os.environ['STUB_BILLING_TABLE']}" in result.stderr


def test_billing_without_a_table_says_how_to_set_it_and_runs_no_query():
    result = run(
        *workflow("billing.show_costs"), code=2, separate=True, STUB_BILLING_TABLE=""
    )
    assert "BILLING_TABLE is required. Run gcp setup billing" in result.stderr
    run(*workflow("billing.show_costs"), code=None, STUB_PROJECT="")
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )


def test_billing_rejects_a_table_month_or_limit_that_is_not_valid_and_runs_no_query():
    for table in [
        "a.b.gcp_billing_export_v1_0A1B2C_3D4E5F_6A7B8C",
        "a.b.gcp_billing_export_resource_v1_x` WHERE TRUE --",
        "gcp_billing_export_resource_v1_x",
    ]:
        run(*workflow("billing.show_costs"), code=2, STUB_BILLING_TABLE=table)
    for args in [
        ("2026-13",),
        ("202611",),
        ("2026-1",),
        ("2026-11", "0"),
        ("2026-11", "-1"),
        ("2026-11", "ten"),
        ("2026-11", "1000000"),
    ]:
        run(*workflow("billing.show_costs", *args), code=2)
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )


def test_missing_export_shows_console_and_skips_query():
    result = run(
        *workflow("billing.show_costs"),
        code=1,
        SHOW_ERROR="Not found: Table admin:billing.test",
    )
    assert "Detailed usage cost for billing-admin.billing" in result.stdout
    assert (
        "https://console.cloud.google.com/billing/0A1B2C-3D4E5F-6A7B8C/export"
        in result.stdout
    )
    assert "wait for the first export" in result.stdout
    assert not Path(os.environ["CALLS"]).read_text()


def test_export_access_error_is_not_reported_as_pending():
    result = run(*workflow("billing.show_costs"), code=4, SHOW_ERROR="Access Denied")
    assert "Access Denied" in result.stdout
    assert "wait for the first export" not in result.stdout
    assert not Path(os.environ["CALLS"]).read_text()
