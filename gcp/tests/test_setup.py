import os
import time
from pathlib import Path
from unittest import mock

import pytest

from .fake import Reply

TABLE = "gcp_billing_export_resource_v1_ABC123_456DEF_789ABC"
CONSOLE = "https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export"
ENABLE = (
    "gcloud",
    "services",
    "enable",
    "cloudasset.googleapis.com",
    "--project=sample-project",
)
DESCRIBE = (
    "gcloud",
    "billing",
    "projects",
    "describe",
    "sample-project",
    "--format=value(billingAccountName)",
)


def make(location, dataset):
    return ("bq", f"--location={location}", "mk", "--dataset", "--force", dataset)


def show(table):
    return ("bq", "--format=json", "show", table)


def printenv(args, options):
    name = os.environ["GCP_TARGET"]
    lines = (Path.home() / ".config/gcp" / f"{name}.env").read_text().splitlines()
    values = dict(line.partition("=")[::2] for line in lines)
    return Reply(
        f"CLOUDSDK_CORE_PROJECT={values.get('GOOGLE_CLOUD_PROJECT', '')}\0"
        f"GCP_TARGET={name}\0"
        f"LOCATION={values.get('LOCATION', '')}\0"
        f"BILLING_TABLE={values.get('BILLING_TABLE', '')}\0"
    )


def not_found(args, options):
    return Reply(f"Not found: Table {args[3]}\n", 1)


@pytest.fixture
def dev(home):
    return home / ".config/gcp/dev.env"


@pytest.fixture
def admin(home):
    return home / ".config/gcp/admin.env"


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(GOOGLE_CLOUD_PROJECT="sample-project")
    fake_cloud.on("printenv", "-0", handler=printenv)
    fake_cloud.reply("gcloud", "services")
    fake_cloud.reply(*DESCRIBE, stdout="billingAccounts/ABC123-456DEF-789ABC\n")
    fake_cloud.on("bq", "--format=json", "show", handler=not_found)
    fake_cloud.reply("bq", stdout="bq output\n")


@pytest.fixture
def calls(fake_cloud):
    return lambda: [call for call in fake_cloud.calls if call[0] != "printenv"]


@pytest.fixture
def run(gcp, capsys, monkeypatch):
    def run(*args, code=0, **env):
        with monkeypatch.context() as patch:
            for key, value in env.items():
                patch.setenv(key, value)
            status = gcp(*args)
        if code is None:
            assert status != 0
        else:
            assert status == code
        return capsys.readouterr()

    return run


@pytest.fixture
def tokyo():
    with mock.patch.dict(os.environ, TZ="Asia/Tokyo"):
        time.tzset()
        yield
    time.tzset()


def append(path, text):
    with path.open("a") as stream:
        stream.write(text)


def test_setup_resources_enables_only_the_cloud_asset_api_in_the_target_project(
    run, calls, dev
):
    append(dev, "BILLING_TABLE=old\n")
    original = dev.read_bytes()
    run("setup", "resources", CLOUDSDK_CORE_PROJECT="other-project")
    assert calls() == [ENABLE]
    assert dev.read_bytes() == original


def test_setup_resources_requires_a_target_and_rejects_billing_options_before_enabling_the_api(
    run, calls
):
    run(
        "setup",
        "resources",
        code=2,
        GCP_TARGET="",
        CLOUDSDK_CORE_PROJECT="other-project",
    )
    run("setup", "resources", "--dataset", "costs", code=2)
    run("setup", "resources", "--dataset", "", code=2)
    run("setup", "resources", "--export-target", "admin", code=2)
    run("setup", "resources", "--create", code=None)
    run("setup", "resources", "EU", code=None)
    assert not calls()


def test_setup_resources_passes_on_the_exit_code_when_api_enablement_fails(
    run, fake_cloud
):
    fake_cloud.reply("gcloud", "services", code=3)
    run("setup", "resources", code=3)


def test_setup_billing_creates_a_regional_dataset_for_a_zone_and_keeps_the_zone_when_saving_the_table(
    run, calls, dev
):
    append(dev, "LOCATION=asia-northeast1-a\n")
    result = run(
        "setup", "billing", CLOUDSDK_CORE_PROJECT="other-project", LOCATION="US"
    )
    assert CONSOLE in result.err.splitlines()
    assert "Detailed usage cost for sample-project.billing" in result.err
    assert "run gcp billing" in result.err
    assert "gcp setup billing" not in result.err
    assert calls() == [
        DESCRIBE,
        make("asia-northeast1", "sample-project:billing"),
        show(f"sample-project:billing.{TABLE}"),
    ]
    assert (
        f"BILLING_TABLE=sample-project.billing.{TABLE}" in dev.read_text().splitlines()
    )
    run("setup", "billing")
    assert dev.read_text() == (
        "GOOGLE_CLOUD_PROJECT=sample-project\n"
        "LOCATION=asia-northeast1-a\n"
        f"BILLING_TABLE=sample-project.billing.{TABLE}\n"
    )


def test_setup_billing_supports_a_central_dataset_and_preserves_unrelated_settings(
    run, calls, dev
):
    append(dev, "LOCATION=EU\nBILLING_TABLE=old\nMYSQL_PWD=a=b")
    result = run("setup", "billing", "--dataset", "admin-project.costs")
    output = result.out + result.err
    assert CONSOLE in output.splitlines()
    assert "Detailed usage cost for admin-project.costs" in output
    assert calls() == [
        DESCRIBE,
        make("EU", "admin-project:costs"),
        show(f"admin-project:costs.{TABLE}"),
    ]
    assert dev.read_text() == (
        "GOOGLE_CLOUD_PROJECT=sample-project\n"
        "LOCATION=EU\n"
        "MYSQL_PWD=a=b\n"
        f"BILLING_TABLE=admin-project.costs.{TABLE}\n"
    )


def test_setup_billing_uses_the_export_target_s_project_and_location_but_saves_the_table_on_the_selected_target(
    run, calls, dev, admin
):
    admin.write_text(
        "GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=EU\nBILLING_TABLE=other\n"
    )
    original = admin.read_bytes()
    result = run(
        "setup",
        "billing",
        "--export-target",
        "admin",
        CLOUDSDK_CORE_PROJECT="other-project",
        GOOGLE_CLOUD_PROJECT="other-project",
        LOCATION="US",
    )
    output = result.out + result.err
    assert CONSOLE in output.splitlines()
    assert "Detailed usage cost for admin-project.billing" in output
    assert calls() == [
        DESCRIBE,
        make("EU", "admin-project:billing"),
        show(f"admin-project:billing.{TABLE}"),
    ]
    assert dev.read_text() == (
        "GOOGLE_CLOUD_PROJECT=sample-project\n"
        f"BILLING_TABLE=admin-project.billing.{TABLE}\n"
    )
    assert admin.read_bytes() == original


def test_setup_billing_accepts_only_a_bare_dataset_name_with_an_export_target(
    run, calls, dev, admin
):
    append(dev, "LOCATION=US\n")
    admin.write_text("GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=us-west1-b\n")
    run(
        "setup",
        "billing",
        "--export-target",
        "admin",
        "--dataset",
        "other-project.costs",
        code=2,
    )
    assert not calls()
    run("setup", "billing", "--export-target", "admin", "--dataset", code=2)
    run("setup", "billing", "--export-target", "--dataset", "costs", code=2)
    assert not calls()
    run("setup", "billing", "--export-target=admin", "--dataset=costs")
    assert make("us-west1", "admin-project:costs") in calls()
    assert f"BILLING_TABLE=admin-project.costs.{TABLE}" in dev.read_text().splitlines()


def test_setup_billing_rejects_invalid_or_incomplete_export_targets_before_cloud_calls(
    run, calls, dev, admin
):
    append(dev, "LOCATION=US\nBILLING_TABLE=old\n")
    original = dev.read_bytes()
    run("setup", "billing", "--export-target", "", code=2)
    run("setup", "billing", "--export-target", "../admin", code=2)
    result = run("setup", "billing", "--export-target", "admin", code=2)
    assert "gcp target add admin" in result.out + result.err
    admin.write_text("LOCATION=EU\n")
    result = run("setup", "billing", "--export-target", "admin", code=2)
    assert "GOOGLE_CLOUD_PROJECT" in result.out + result.err
    admin.write_text("GOOGLE_CLOUD_PROJECT=admin-project\n")
    result = run("setup", "billing", "--export-target", "admin", code=2)
    assert "LOCATION" in result.out + result.err
    assert "admin" in result.out + result.err
    assert not calls()
    assert dev.read_bytes() == original


def test_setup_billing_cannot_replace_a_missing_option_value_with_a_later_occurrence(
    run, calls, dev, admin
):
    append(dev, "LOCATION=EU\n")
    original = dev.read_bytes()
    admin.write_text("GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=EU\n")
    run(
        "setup", "billing", "--dataset", "--export-target", "--dataset", "costs", code=2
    )
    run("setup", "billing", "--dataset", "--help", "--dataset", "costs", code=2)
    run("setup", "billing", "--export-target=", "--export-target", "admin", code=2)
    assert not calls()
    assert dev.read_bytes() == original


def test_setup_billing_preserves_the_target_and_reports_the_console_url_and_dataset_error_on_failure(
    run, fake_cloud, dev
):
    append(dev, "LOCATION=EU\nBILLING_TABLE=old\n")
    original = dev.read_bytes()
    fake_cloud.reply(*DESCRIBE, stdout="billingAccounts/111111-222222-333333\n")
    fake_cloud.reply("bq", stdout="bq output\n", code=3)
    result = run("setup", "billing", code=3)
    assert (
        "https://console.cloud.google.com/billing/111111-222222-333333/export"
        in result.err.splitlines()
    )
    assert "bq output" in result.err.splitlines()
    assert dev.read_bytes() == original


def test_setup_stops_before_bigquery_without_a_selected_target_valid_dataset_or_account(
    run, calls, fake_cloud, dev
):
    append(dev, "LOCATION=EU\n")
    run("setup", "billing", code=2, GCP_TARGET="")
    run("setup", "billing", "--dataset", "", code=2)
    run("setup", "billing", "--dataset", "invalid.name.extra", code=2)
    assert not calls()
    fake_cloud.reply(*DESCRIBE, stdout="\n")
    result = run("setup", "billing", code=1)
    assert "console.cloud.google.com" not in result.out + result.err
    assert calls() == [DESCRIBE]
    assert "BILLING_TABLE" not in dev.read_text()


def test_setup_billing_stops_before_cloud_calls_and_explains_how_to_set_a_missing_or_empty_target_location(
    run, calls, dev
):
    result = run("setup", "billing", code=2, LOCATION="US")
    assert "LOCATION" in result.err
    assert "gcp target edit" in result.err
    assert ".config/gcp/dev.env" in result.err
    append(dev, "LOCATION=\n")
    run("setup", "billing", code=2)
    assert not calls()
    assert "BILLING_TABLE" not in dev.read_text()


def test_setup_billing_rejects_creation_flags_and_command_line_locations_before_cloud_calls(
    run, calls, dev
):
    append(dev, "LOCATION=asia-northeast1-a\n")
    run("setup", "billing", "EU", code=None)
    run("setup", "billing", "--create", code=None)
    run("setup", "billing", "--create-location", code=None)
    run("setup", "billing", "--create-location", "EU", code=None)
    assert not calls()


def test_setup_rechecks_saved_cross_project_export_without_creating_a_local_dataset(
    run, calls, fake_cloud, dev
):
    dev.write_text(
        f"GOOGLE_CLOUD_PROJECT=sample-project\nBILLING_TABLE=admin-project.costs.{TABLE}\n"
    )
    fake_cloud.reply(*show(f"admin-project:costs.{TABLE}"), stdout="1\n")
    result = run("setup", "billing")
    assert "Export table found" in result.out
    assert CONSOLE not in result.out + result.err
    assert calls() == [show(f"admin-project:costs.{TABLE}")]


def test_doctor_only_reads_the_saved_export_metadata(
    run, calls, fake_cloud, dev, tokyo
):
    append(dev, f"BILLING_TABLE=admin-project.costs.{TABLE}\n")
    original = dev.read_bytes()
    fake_cloud.reply(
        *show(f"admin-project:costs.{TABLE}"),
        stdout='{"lastModifiedTime":"1704067200000"}\n',
    )
    out = run("doctor").out
    assert "admin-project.costs" in out
    assert "Found" in out
    assert "2024-01-01 09:00 JST" in out
    assert "Enabled" not in out
    assert calls() == [show(f"admin-project:costs.{TABLE}")]
    assert dev.read_bytes() == original


def test_doctor_reports_missing_or_invalid_settings_before_checking_the_table(
    run, calls, dev
):
    assert "gcp use" in run("doctor", GCP_TARGET="", code=2).err
    assert "gcp setup billing" in run("doctor", code=2).err
    append(dev, "BILLING_TABLE=invalid\n")
    assert "gcp target edit" in run("doctor", code=2).err
    assert not calls()


def test_doctor_distinguishes_missing_table_from_access_and_metadata_errors(
    run, fake_cloud, dev
):
    append(dev, f"BILLING_TABLE=sample-project.billing.{TABLE}\n")
    missing = run("doctor", code=1).err
    assert CONSOLE in missing
    assert "wait for the first export" in missing
    table = show(f"sample-project:billing.{TABLE}")
    fake_cloud.reply(*table, stdout="Access Denied\n", code=1)
    denied = run("doctor", code=1).err
    assert "Access Denied" in denied
    assert CONSOLE not in denied
    fake_cloud.reply(*table, stdout="{}\n")
    assert "lastModifiedTime" in run("doctor", code=1).err
