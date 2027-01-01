import os

import pytest

from .fake import Reply

LOGIN = ("gcloud", "auth", "login", "--no-launch-browser")
ADC_LOGIN = ("gcloud", "auth", "application-default", "login", "--no-launch-browser")
BACKUP = (
    "gcloud",
    "sql",
    "backups",
    "create",
    "--project=sample-project",
    "--instance=source",
    "--async",
    "--format=value(name)",
)
WAIT = (
    "gcloud",
    "sql",
    "operations",
    "wait",
    "operation-1",
    "--project=sample-project",
    "--timeout=3600",
)
SEARCH = ("gcloud", "asset", "search-all-resources")
TABLE = "sample-project.billing.gcp_billing_export_resource_v1_ABC123_456DEF_789ABC"
SUBSCRIPTIONS = ("gcloud", "--project=sample-project", "pubsub", "subscriptions")


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(GOOGLE_CLOUD_PROJECT="sample-project", LOCATION="asia-northeast1-a")
    fake_cloud.settings(
        CLOUDSDK_CORE_PROJECT="sample-project",
        INSTANCE_NAME="source",
        LOCATION="asia-northeast1-a",
        CLUSTER_NAME="cluster",
        CLOUDSDK_CONFIG="/settings",
        BILLING_TABLE=TABLE,
    )
    fake_cloud.reply(*LOGIN)
    fake_cloud.reply(*ADC_LOGIN)
    fake_cloud.reply(*BACKUP, stdout="operation-1\n")
    fake_cloud.reply("gcloud", "sql", "operations", "wait")
    fake_cloud.reply(*SEARCH, stdout="[]\n")
    fake_cloud.reply("bq", "--format=json", "show", stdout="{}\n")
    fake_cloud.reply("bq", "--project_id=sample-project")
    fake_cloud.reply("curl", "-fsSL", "https://api.ipify.org", stdout="192.0.2.10\n")
    fake_cloud.reply("test", "!", "-f", code=1)
    fake_cloud.reply("cat", stdout="192.0.2.1/32\n")
    fake_cloud.reply(
        "gcloud",
        "container",
        "clusters",
        "describe",
        stdout='{"etag":"1","controlPlaneEndpointsConfig":{"ipEndpointsConfig":'
        '{"authorizedNetworksConfig":{"enabled":true}}}}',
    )


def searched(fake_cloud):
    return " ".join(fake_cloud.commands("search-all-resources")[-1])


def test_auth_signs_in_to_gcloud_in_the_foreground_without_a_target(
    fake_cloud, gcp, monkeypatch
):
    monkeypatch.setenv("GCP_TARGET", "")
    assert gcp("auth") == 0
    assert fake_cloud.calls == [LOGIN]
    assert fake_cloud.published == [None]


def test_login_signs_in_to_the_cli_and_login_adc_only_sets_application_default_credentials(
    fake_cloud, gcp, capsys
):
    assert gcp("login") == 0
    assert fake_cloud.calls == [LOGIN]
    assert not capsys.readouterr().err
    assert gcp("login", "--adc-only") == 0
    assert fake_cloud.calls[1:] == [ADC_LOGIN]


def test_login_adc_signs_in_to_the_cli_and_then_sets_application_default_credentials(
    fake_cloud, gcp
):
    assert gcp("login", "--adc") == 0
    assert fake_cloud.calls == [LOGIN, ADC_LOGIN]
    assert fake_cloud.published == [None]


def test_login_adc_stops_when_the_cli_sign_in_fails(fake_cloud, gcp):
    fake_cloud.reply(*LOGIN, code=3)
    assert gcp("login", "--adc") == 3
    assert fake_cloud.calls == [LOGIN]
    assert not fake_cloud.published


def test_dev_opens_bash_in_the_directory_it_is_called_from_and_returns_its_status(
    fake_cloud, gcp, tmp_path, monkeypatch
):
    work = tmp_path / "my work"
    work.mkdir()
    monkeypatch.chdir(work)
    monkeypatch.setenv("PWD", str(work))
    seen = []

    def shell(args, options):
        seen.append((os.getcwd(), os.environ["PWD"]))
        return Reply(code=3)

    fake_cloud.on("bash", handler=shell)
    assert gcp("dev") == 3
    assert fake_cloud.calls == [("bash",)]
    assert seen == [(str(work), str(work))]


def test_sql_backup_forwards_the_location_and_description_as_separate_arguments(
    fake_cloud, gcp
):
    assert (
        gcp("sql", "backup", "--description", "before release", "--location", "asia")
        == 0
    )
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        (*BACKUP, "--description=before release", "--location=asia"),
        WAIT,
    ]
    assert gcp("sql", "backup") == 0
    assert fake_cloud.commands("create")[-1] == BACKUP


def test_resources_requests_a_summary_by_default_and_forwards_all_or_service(
    fake_cloud, gcp, capsys
):
    assert gcp("resources") == 0
    assert "0 services, 0 resources" in capsys.readouterr().out
    assert "compute.googleapis.com/Instance" in searched(fake_cloud)
    assert gcp("resources", "--all") == 0
    assert "--asset-types" not in searched(fake_cloud)
    assert gcp("resources", "--service", "compute") == 0
    assert r"--asset-types=^compute\.googleapis\.com/.*" in searched(fake_cloud)
    assert "No resources found for compute." in capsys.readouterr().out


def test_resources_rejects_an_empty_service_before_querying_resources(
    fake_cloud, gcp, capsys
):
    assert gcp("resources", "--service", "") == 2
    assert not capsys.readouterr().out
    assert not fake_cloud.calls


def test_resources_requires_a_value_for_service_before_querying_resources(
    fake_cloud, gcp
):
    assert gcp("resources", "--service") != 0
    assert not fake_cloud.calls


def test_billing_forwards_each_option_to_the_query(fake_cloud, gcp):
    assert gcp("billing", "--month", "2026-11", "--limit", "5") == 0
    query = fake_cloud.calls[-1]
    assert query[:2] == ("bq", "--project_id=sample-project")
    assert "--parameter=month::202611" in query
    assert "--parameter=limit:INT64:5" in query
    assert gcp("billing") == 0
    query = fake_cloud.calls[-1]
    assert "--parameter=month::" in query
    assert "--parameter=limit:INT64:50" in query


def test_pubsub_keeps_its_selected_project_and_removes_the_subscription_on_failure(
    fake_cloud, gcp
):
    targets = []

    def record(code):
        def handler(args, options):
            targets.append(options["env"].get("GCP_TARGET"))
            return Reply(code=code)

        return handler

    fake_cloud.on(*SUBSCRIPTIONS, "create", handler=record(0))
    fake_cloud.on(*SUBSCRIPTIONS, "pull", handler=record(7))
    fake_cloud.on(*SUBSCRIPTIONS, "delete", handler=record(0))
    topic = "projects/example/topics/events"
    assert gcp("pubsub", "listen", topic) == 7
    create, pull, delete = fake_cloud.calls[1:]
    assert create[:5] == (*SUBSCRIPTIONS, "create")
    assert create[6:8] == ("--topic", topic)
    subscription = create[5]
    assert subscription.startswith("listen-events-")
    assert pull[:6] == (*SUBSCRIPTIONS, "pull", subscription)
    assert delete == (*SUBSCRIPTIONS, "delete", subscription, "--quiet")
    assert targets == [None, None, None]


@pytest.mark.parametrize(
    "args",
    [
        "login --adc --adc-only",
        "login --yes",
        "pubsub listen",
        "pubsub listen topic extra",
        "sql down --force",
        "sql backup --description",
        "sql backup --project=another",
        "sql backup --format=json",
        "sql mysql-client -9",
        "gke network --dryrun",
        "gke auth --project other",
        "resources --service --all",
        "billing --month --limit",
        "resources --all --service run",
        "resources --unknown",
        "billing --month",
        "audit --since",
        "audit --force",
    ],
)
def test_invalid_arguments_fail_before_running_commands(fake_cloud, gcp, capsys, args):
    assert gcp(*args.split()) == 2
    output = capsys.readouterr()
    assert not output.out
    assert "Error:" in output.err
    assert not fake_cloud.calls


def test_gke_network_previews_in_python_without_sending_an_update(
    fake_cloud, gcp, capsys
):
    assert gcp("gke", "network", "--dry-run") == 0
    assert capsys.readouterr().out.splitlines() == [
        "Dry run for cluster sample-project/asia-northeast1-a/cluster",
        "Add 192.0.2.10/32",
    ]
    assert not fake_cloud.commands("print-access-token")
    assert not fake_cloud.commands("mktemp")


def test_backup_accepts_a_literal_option_like_description(fake_cloud, gcp):
    assert gcp("sql", "backup", "--description", "--nightly", "--location=EU") == 0
    assert fake_cloud.commands("create")[-1][-2:] == (
        "--description=--nightly",
        "--location=EU",
    )


@pytest.mark.parametrize(
    "args",
    [
        *(
            args
            for flag in ["--description", "--location"]
            for args in (
                [flag],
                [flag, ""],
                [flag, "--help"],
                [f"{flag}=", flag, "asia"],
                [flag, "asia", f"{flag}=eu"],
            )
        ),
        ["--description", "--location"],
        ["--description", "--location", "EU"],
    ],
)
def test_backup_rejects_missing_empty_and_repeated_values_before_starting_a_backup(
    fake_cloud, gcp, args
):
    assert gcp("sql", "backup", *args) == 2
    assert not fake_cloud.calls


@pytest.mark.parametrize(
    "args",
    [
        "login --adc --adc",
        "gke network --dry-run --dry-run",
        "sql mysql-client -8 -8",
        "resources --all --all",
        "resources --service run --service compute",
    ],
)
def test_duplicate_switches_fail_before_any_external_command_runs(
    fake_cloud, gcp, args
):
    assert gcp(*args.split()) == 2
    assert not fake_cloud.calls
