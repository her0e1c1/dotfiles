import os
import shutil
from pathlib import Path

import pytest

from ..support import run, stub

TABLE = "gcp_billing_export_resource_v1_ABC123_456DEF_789ABC"
CONSOLE = "https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export"


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("PATH", f"{Path.cwd()}:{os.environ['PATH']}")
    monkeypatch.setenv("CALLS", f"{Path.cwd()}/calls")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=sample-project\n"
    )
    stub(
        Path("cloud"),
        r"""#!/usr/bin/env python3
import os
import sys

if sys.argv[1:] == ["printenv", "-0"]:
    from gcp_cli.target import target_environment, target_file
    from gcp_cli.target_config import load

    name = os.environ["GCP_TARGET"]
    target = load(target_file(name), target_environment())
    print(f"CLOUDSDK_CORE_PROJECT={target['GOOGLE_CLOUD_PROJECT']}\0GCP_TARGET={name}\0", end="")
    for key in ("LOCATION", "BILLING_TABLE"):
        print(f"{key}={target[key]}\0", end="")
else:
    os.execvp(sys.argv[1], sys.argv[1:])
""",
    )
    stub(
        Path("gcloud"),
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
if [[ $1 == services ]]; then
  exit "${GCLOUD_EXIT:-0}"
fi
echo "${ACCOUNT-billingAccounts/ABC123-456DEF-789ABC}"
""",
    )
    stub(
        Path("bq"),
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
if [[ $2 == show ]]; then
  if [[ -z $FOUND ]]; then
    echo "${SHOW_ERROR:-Not found: Table $3}"
    exit 1
  fi
  echo "$FOUND"
  exit 0
fi
echo "bq output"
exit "${BQ_EXIT:-0}"
""",
    )


def test_setup_resources_enables_only_the_cloud_asset_api_in_the_target_project():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("BILLING_TABLE=old\n")
    shutil.copy2(Path.home() / ".config/gcp/dev.env", "original")
    run("gcp", "setup", "resources", CLOUDSDK_CORE_PROJECT="other-project")
    assert (
        Path(os.environ["CALLS"]).read_text()
        == "services enable cloudasset.googleapis.com --project=sample-project\n"
    )
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/dev.env").read_bytes()
    )


def test_setup_resources_requires_a_target_and_rejects_billing_options_before_enabling_the_api():
    run(
        "gcp",
        "setup",
        "resources",
        code=2,
        GCP_TARGET="",
        CLOUDSDK_CORE_PROJECT="other-project",
    )
    run("gcp", "setup", "resources", "--dataset", "costs", code=2)
    run("gcp", "setup", "resources", "--dataset", "", code=2)
    run("gcp", "setup", "resources", "--export-target", "admin", code=2)
    run("gcp", "setup", "resources", "--create", code=None)
    run("gcp", "setup", "resources", "EU", code=None)
    assert not Path(os.environ["CALLS"]).exists()


def test_setup_resources_passes_on_the_exit_code_when_api_enablement_fails():
    run("gcp", "setup", "resources", code=3, GCLOUD_EXIT="3")


def test_setup_billing_creates_a_regional_dataset_for_a_zone_and_keeps_the_zone_when_saving_the_table(
    monkeypatch,
):
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=asia-northeast1-a\n")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "other-project")
    monkeypatch.setenv("LOCATION", "US")
    result = run("gcp", "setup", "billing", separate=True)
    assert CONSOLE in result.stderr.splitlines()
    assert "Detailed usage cost for sample-project.billing" in result.stderr
    assert "run gcp billing" in result.stderr
    assert "gcp setup billing" not in result.stderr
    assert (
        Path(os.environ["CALLS"]).read_text()
        == r"""billing projects describe sample-project --format=value(billingAccountName)
--location=asia-northeast1 mk --dataset --force sample-project:billing
--format=json show sample-project:billing.gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
"""
    )
    assert (
        f"BILLING_TABLE=sample-project.billing.{TABLE}"
        in (Path.home() / ".config/gcp/dev.env").read_text().splitlines()
    )
    run("gcp", "setup", "billing")
    assert (
        (Path.home() / ".config/gcp/dev.env").read_text()
        == f"GOOGLE_CLOUD_PROJECT=sample-project\nLOCATION=asia-northeast1-a\nBILLING_TABLE=sample-project.billing.{TABLE}"
        + "\n"
    )


def test_setup_billing_supports_a_central_dataset_and_preserves_unrelated_settings():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=EU\nBILLING_TABLE=old\nMYSQL_PWD=a=b")
    result = run("gcp", "setup", "billing", "--dataset", "admin-project.costs")
    assert CONSOLE in result.stdout.splitlines()
    assert "Detailed usage cost for admin-project.costs" in result.stdout
    assert (
        Path(os.environ["CALLS"]).read_text()
        == r"""billing projects describe sample-project --format=value(billingAccountName)
--location=EU mk --dataset --force admin-project:costs
--format=json show admin-project:costs.gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
"""
    )
    assert (
        (Path.home() / ".config/gcp/dev.env").read_text()
        == f"GOOGLE_CLOUD_PROJECT=sample-project\nLOCATION=EU\nMYSQL_PWD=a=b\nBILLING_TABLE=admin-project.costs.{TABLE}"
        + "\n"
    )


def test_setup_billing_uses_the_export_target_s_project_and_location_but_saves_the_table_on_the_selected_target(
    monkeypatch,
):
    (
        Path.home() / ".config/gcp/admin.env"
    ).write_text(r"""GOOGLE_CLOUD_PROJECT=admin-project
LOCATION=EU
BILLING_TABLE=other
""")
    shutil.copy2(Path.home() / ".config/gcp/admin.env", "original")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "other-project")
    monkeypatch.setenv("GOOGLE_CLOUD_PROJECT", "other-project")
    monkeypatch.setenv("LOCATION", "US")
    result = run("gcp", "setup", "billing", "--export-target", "admin")
    assert CONSOLE in result.stdout.splitlines()
    assert "Detailed usage cost for admin-project.billing" in result.stdout
    assert (
        Path(os.environ["CALLS"]).read_text()
        == r"""billing projects describe sample-project --format=value(billingAccountName)
--location=EU mk --dataset --force admin-project:billing
--format=json show admin-project:billing.gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
"""
    )
    assert (
        (Path.home() / ".config/gcp/dev.env").read_text()
        == f"GOOGLE_CLOUD_PROJECT=sample-project\nBILLING_TABLE=admin-project.billing.{TABLE}"
        + "\n"
    )
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/admin.env").read_bytes()
    )


def test_setup_billing_accepts_only_a_bare_dataset_name_with_an_export_target():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=US\n")
    (Path.home() / ".config/gcp/admin.env").write_text(
        "GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=us-west1-b\n"
    )
    run(
        "gcp",
        "setup",
        "billing",
        "--export-target",
        "admin",
        "--dataset",
        "other-project.costs",
        code=2,
    )
    assert not Path(os.environ["CALLS"]).exists()
    run("gcp", "setup", "billing", "--export-target", "admin", "--dataset", code=2)
    run("gcp", "setup", "billing", "--export-target", "--dataset", "costs", code=2)
    assert not Path(os.environ["CALLS"]).exists()
    run("gcp", "setup", "billing", "--export-target=admin", "--dataset=costs")
    assert (
        "--location=us-west1 mk --dataset --force admin-project:costs"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert (
        f"BILLING_TABLE=admin-project.costs.{TABLE}"
        in (Path.home() / ".config/gcp/dev.env").read_text().splitlines()
    )


def test_setup_billing_rejects_invalid_or_incomplete_export_targets_before_cloud_calls():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=US\nBILLING_TABLE=old\n")
    shutil.copy2(Path.home() / ".config/gcp/dev.env", "original")
    run("gcp", "setup", "billing", "--export-target", "", code=2)
    run("gcp", "setup", "billing", "--export-target", "../admin", code=2)
    result = run("gcp", "setup", "billing", "--export-target", "admin", code=2)
    assert "gcp target add admin" in result.stdout
    (Path.home() / ".config/gcp/admin.env").write_text("LOCATION=EU\n")
    result = run("gcp", "setup", "billing", "--export-target", "admin", code=2)
    assert "GOOGLE_CLOUD_PROJECT" in result.stdout
    (Path.home() / ".config/gcp/admin.env").write_text(
        "GOOGLE_CLOUD_PROJECT=admin-project\n"
    )
    result = run("gcp", "setup", "billing", "--export-target", "admin", code=2)
    assert "LOCATION" in result.stdout
    assert "admin" in result.stdout
    assert not Path(os.environ["CALLS"]).exists()
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/dev.env").read_bytes()
    )


def test_setup_billing_cannot_replace_a_missing_option_value_with_a_later_occurrence():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=EU\n")
    shutil.copy2(Path.home() / ".config/gcp/dev.env", "original")
    (Path.home() / ".config/gcp/admin.env").write_text(
        "GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=EU\n"
    )
    run(
        "gcp",
        "setup",
        "billing",
        "--dataset",
        "--export-target",
        "--dataset",
        "costs",
        code=2,
    )
    run(
        "gcp",
        "setup",
        "billing",
        "--dataset",
        "--help",
        "--dataset",
        "costs",
        code=2,
    )
    run(
        "gcp",
        "setup",
        "billing",
        "--export-target=",
        "--export-target",
        "admin",
        code=2,
    )
    assert not Path(os.environ["CALLS"]).exists()
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/dev.env").read_bytes()
    )


def test_setup_billing_preserves_the_target_and_reports_the_console_url_and_dataset_error_on_failure():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=EU\nBILLING_TABLE=old\n")
    shutil.copy2(Path.home() / ".config/gcp/dev.env", "original")
    result = run(
        "gcp",
        "setup",
        "billing",
        code=3,
        separate=True,
        ACCOUNT="billingAccounts/111111-222222-333333",
        BQ_EXIT="3",
    )
    assert (
        "https://console.cloud.google.com/billing/111111-222222-333333/export"
        in result.stderr.splitlines()
    )
    assert "bq output" in result.stderr.splitlines()
    assert (
        Path("original").read_bytes()
        == (Path.home() / ".config/gcp/dev.env").read_bytes()
    )


def test_setup_stops_before_bigquery_without_a_selected_target_valid_dataset_or_account():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=EU\n")
    run("gcp", "setup", "billing", code=2, GCP_TARGET="")
    run("gcp", "setup", "billing", "--dataset", "", code=2)
    run("gcp", "setup", "billing", "--dataset", "invalid.name.extra", code=2)
    assert not Path(os.environ["CALLS"]).exists()
    result = run("gcp", "setup", "billing", code=1, ACCOUNT="")
    assert "console.cloud.google.com" not in result.stdout
    assert len(Path(os.environ["CALLS"]).read_text().splitlines()) == 1
    assert "BILLING_TABLE" not in (Path.home() / ".config/gcp/dev.env").read_text()


def test_setup_billing_stops_before_cloud_calls_and_explains_how_to_set_a_missing_or_empty_target_location():
    result = run("gcp", "setup", "billing", code=2, separate=True, LOCATION="US")
    assert "LOCATION" in result.stderr
    assert "gcp target edit" in result.stderr
    assert ".config/gcp/dev.env" in result.stderr
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=\n")
    run("gcp", "setup", "billing", code=2)
    assert not Path(os.environ["CALLS"]).exists()
    assert "BILLING_TABLE" not in (Path.home() / ".config/gcp/dev.env").read_text()


def test_setup_billing_rejects_creation_flags_and_command_line_locations_before_cloud_calls():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("LOCATION=asia-northeast1-a\n")
    run("gcp", "setup", "billing", "EU", code=None)
    run("gcp", "setup", "billing", "--create", code=None)
    run("gcp", "setup", "billing", "--create-location", code=None)
    run("gcp", "setup", "billing", "--create-location", "EU", code=None)
    assert not Path(os.environ["CALLS"]).exists()


def test_setup_rechecks_saved_cross_project_export_without_creating_a_local_dataset():
    path = Path.home() / ".config/gcp/dev.env"
    path.write_text(
        f"GOOGLE_CLOUD_PROJECT=sample-project\nBILLING_TABLE=admin-project.costs.{TABLE}\n"
    )
    result = run("gcp", "setup", "billing", FOUND="1")
    assert "Export table found" in result.stdout
    assert CONSOLE not in result.stdout
    assert (
        Path(os.environ["CALLS"]).read_text()
        == f"--format=json show admin-project:costs.{TABLE}\n"
    )


def test_doctor_only_reads_the_saved_export_metadata():
    path = Path.home() / ".config/gcp/dev.env"
    with path.open("a") as stream:
        stream.write(f"BILLING_TABLE=admin-project.costs.{TABLE}\n")
    original = path.read_bytes()
    result = run(
        "gcp", "doctor", FOUND='{"lastModifiedTime":"1704067200000"}', TZ="Asia/Tokyo"
    )
    assert "admin-project.costs" in result.stdout
    assert "Found" in result.stdout
    assert "2024-01-01 09:00 JST" in result.stdout
    assert "Enabled" not in result.stdout
    assert (
        Path(os.environ["CALLS"]).read_text()
        == f"--format=json show admin-project:costs.{TABLE}\n"
    )
    assert path.read_bytes() == original


def test_doctor_reports_missing_or_invalid_settings_before_checking_the_table():
    assert "gcp use" in run("gcp", "doctor", GCP_TARGET="", code=2).stdout
    assert "gcp setup billing" in run("gcp", "doctor", code=2).stdout
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write("BILLING_TABLE=invalid\n")
    assert "gcp target edit" in run("gcp", "doctor", code=2).stdout
    assert not Path(os.environ["CALLS"]).exists()


def test_doctor_distinguishes_missing_table_from_access_and_metadata_errors():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write(f"BILLING_TABLE=sample-project.billing.{TABLE}\n")
    missing = run("gcp", "doctor", code=1).stdout
    assert CONSOLE in missing
    assert "wait for the first export" in missing
    denied = run("gcp", "doctor", code=1, SHOW_ERROR="Access Denied").stdout
    assert "Access Denied" in denied
    assert CONSOLE not in denied
    assert "lastModifiedTime" in run("gcp", "doctor", code=1, FOUND="{}").stdout
