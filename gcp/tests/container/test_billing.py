import os
from pathlib import Path

import pytest

from ..support import run, stub


def query():
    return Path(os.environ["CALLS"]).read_text().split("\n\n", 1)[1]


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud-config")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv(
        "BILLING_TABLE",
        "billing-admin.billing.gcp_billing_export_resource_v1_0A1B2C_3D4E5F_6A7B8C",
    )
    Path(os.environ["CALLS"]).touch()
    stub(
        tmp_path / "bq",
        r"""#!/usr/bin/env bash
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
        "bash",
        "container/billing.sh",
        "costs",
        "--month=2026-11",
        "--limit=5",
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
    run("bash", "container/billing.sh", "costs", separate=True)
    assert "--parameter=month::" in Path(os.environ["CALLS"]).read_text().splitlines()
    assert (
        "--parameter=limit:INT64:50"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert "--max_rows=50" in Path(os.environ["CALLS"]).read_text().splitlines()


def test_billing_reads_the_export_table_and_takes_every_other_value_as_a_parameter():
    run("bash", "container/billing.sh", "costs", "--month=2026-11")
    assert f"FROM `{os.environ['BILLING_TABLE']}`" in query()
    assert "project.id = @project" in query()
    assert "LIMIT @limit" in query()
    assert "sample-project" not in query()
    assert "2026" not in query()


def test_billing_preserves_the_query_error_and_exit_code_and_suggests_checking_the_export_and_access():
    result = run(
        "bash", "container/billing.sh", "costs", code=3, separate=True, BQ_EXIT="3"
    )
    assert not result.stdout
    assert "BigQuery error" in result.stderr.splitlines()
    assert "Detailed usage cost to billing-admin.billing" in result.stderr
    assert f"read {os.environ['BILLING_TABLE']}" in result.stderr


def test_billing_without_a_table_says_how_to_set_it_and_runs_no_query():
    result = run(
        "bash", "container/billing.sh", "costs", code=2, separate=True, BILLING_TABLE=""
    )
    assert "BILLING_TABLE is required. Run gcp setup billing" in result.stderr
    run("bash", "container/billing.sh", "costs", code=None, CLOUDSDK_CORE_PROJECT="")
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )


def test_billing_rejects_a_table_month_or_limit_that_is_not_valid_and_runs_no_query():
    for table in [
        "a.b.gcp_billing_export_v1_0A1B2C_3D4E5F_6A7B8C",
        "a.b.gcp_billing_export_resource_v1_x` WHERE TRUE --",
        "gcp_billing_export_resource_v1_x",
    ]:
        run("bash", "container/billing.sh", "costs", code=2, BILLING_TABLE=table)
    for option in [
        "--month=2026-13",
        "--month=202611",
        "--month=2026-1",
        "--limit=0",
        "--limit=-1",
        "--limit=ten",
        "--limit=1000000",
        "--project=other",
        "--format=json",
    ]:
        run("bash", "container/billing.sh", "costs", option, code=2)
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )
