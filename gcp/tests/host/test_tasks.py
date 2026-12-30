import shutil
from pathlib import Path

import pytest

from ..support import run, stub


def sql_prefix():
    return f"bin/docker\ncompose\n-p\ndev-gcp-dev\n--env-file\n{Path.home()}/.config/gcp/dev.env\n-f\ncompose.sql.yaml\n"


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text("LOCATION=asia-northeast1-a\n")
    stub(Path("bin/docker"), '#!/bin/sh\necho bin/docker\nprintf "%s\\n" "$@"\n')
    stub(
        Path("run.sh"),
        r"""#!/bin/sh
case "$*" in
  "printenv -0")
    printf '%s\0' CLOUDSDK_CORE_PROJECT=sample-project INSTANCE_NAME=source \
      LOCATION=asia-northeast1-a CLUSTER_NAME=cluster CLOUDSDK_CONFIG=/config/gcloud \
      BILLING_TABLE=sample-project.billing.gcp_billing_export_resource_v1_ABC123_456DEF_789ABC ;;
  "gcloud sql backups create "*) printf '%s\n' "$@" >backup; echo operation-1 ;;
  "gcloud asset search-all-resources "*) printf '%s\n' "$@" >search; echo '[]' ;;
  "gcloud pubsub subscriptions create "*)
    test "$CLOUDSDK_CORE_PROJECT" = sample-project && test -z "$GCP_TARGET" || exit 99
    printf '%s\n' "$@" >subscription ;;
  "gcloud pubsub subscriptions pull "*) exit 7 ;;
  "gcloud pubsub subscriptions delete "*) echo "$5" >deleted ;;
  "curl -fsSL https://api.ipify.org") echo 192.0.2.10 ;;
  "bash container/gke.sh read "*) echo 192.0.2.1/32 ;;
  "gcloud container clusters describe "*)
    echo '{"etag":"1","controlPlaneEndpointsConfig":{"ipEndpointsConfig":{"authorizedNetworksConfig":{"enabled":true}}}}' ;;
  "gcloud auth "*|"gcloud sql operations wait "*|"bq "*)
    echo run.sh
    printf '%s\n' "$@" ;;
  *) exit 99 ;;
esac
""",
    )


def test_login_signs_in_to_the_cli_and_login_adc_only_sets_application_default_credentials():
    result = run("./cli.sh", "login", separate=True)
    assert not result.stderr
    assert result.stdout == "run.sh\ngcloud\nauth\nlogin\n--no-launch-browser"
    result = run("./cli.sh", "login", "--adc-only", separate=True)
    assert (
        result.stdout
        == "run.sh\ngcloud\nauth\napplication-default\nlogin\n--no-launch-browser"
    )


def test_login_adc_signs_in_to_the_cli_and_then_sets_application_default_credentials():
    result = run("./cli.sh", "login", "--adc", separate=True)
    assert (
        result.stdout
        == r"""run.sh
gcloud
auth
login
--no-launch-browser
run.sh
gcloud
auth
application-default
login
--no-launch-browser"""
    )


def test_login_adc_stops_when_the_cli_sign_in_fails():
    stub(Path("run.sh"), '#!/bin/sh\necho "$2 $3"\nexit 3\n')
    result = run("./cli.sh", "login", "--adc", code=3, separate=True)
    assert result.stdout == "auth login"


def test_dev_opens_bash_in_the_directory_it_is_called_from_and_returns_its_status(
    monkeypatch,
):
    Path("my work").mkdir(parents=True, exist_ok=True)
    stub(Path("run.sh"), '#!/bin/sh\nprintf "%s\\n" "$PWD" "$@"\nexit 3\n')
    monkeypatch.chdir("my work")
    result = run("../cli.sh", "dev", code=3, separate=True)
    assert result.stdout == f"{Path.cwd()}\nbash"


def test_sql_adminer_starts_and_queries_the_port_with_the_same_target_and_region():
    stub(
        Path("bin/docker"),
        r"""#!/bin/sh
printf '%s\n' "$LOCATION $*" >>calls
case $8 in
up) echo LOCATION=us-central1 >"$HOME/.config/gcp/dev.env" ;;
port) echo 127.0.0.1:12345 ;;
esac
""",
    )
    result = run("./cli.sh", "sql", "adminer", separate=True)
    assert result.stdout == "Adminer: http://127.0.0.1:12345/"
    prefix = f"asia-northeast1 compose -p dev-gcp-dev --env-file {Path.home()}/.config/gcp/dev.env -f compose.sql.yaml"
    assert (
        Path("calls").read_text()
        == f"{prefix} up -d --wait --force-recreate adminer\n{prefix} port adminer 8080"
        + "\n"
    )


def test_sql_mysql_client_selects_the_8_0_client_only_with_8():
    result = run("./cli.sh", "sql", "mysql-client", separate=True)
    assert result.stdout == sql_prefix() + "run\n--rm\n-q\nmysql"
    result = run("./cli.sh", "sql", "mysql-client", "-8", separate=True)
    assert result.stdout == sql_prefix() + "run\n--rm\n-q\nmysql8"


def test_sql_upgrade_check_passes_each_option_to_the_check_as_one_argument():
    result = run(
        "./cli.sh",
        "sql",
        "upgrade-check",
        "--",
        "--target-version=8.4.0",
        "two words",
        separate=True,
    )
    assert (
        result.stdout
        == sql_prefix()
        + r"""run
--rm
-q
-T
mysql
bash
container/mysql.sh
upgrade-check
--target-version=8.4.0
two words"""
    )


def test_sql_backup_forwards_the_location_and_description_as_separate_arguments():
    result = run(
        "./cli.sh",
        "sql",
        "backup",
        "--description",
        "before release",
        "--location",
        "asia",
        separate=True,
    )
    assert Path("backup").read_text().splitlines() == [
        "gcloud",
        "sql",
        "backups",
        "create",
        "--project=sample-project",
        "--instance=source",
        "--async",
        "--format=value(name)",
        "--description=before release",
        "--location=asia",
    ]
    assert result.stdout.splitlines() == [
        "run.sh",
        "gcloud",
        "sql",
        "operations",
        "wait",
        "operation-1",
        "--project=sample-project",
        "--timeout=3600",
    ]
    run("./cli.sh", "sql", "backup")
    assert Path("backup").read_text().splitlines()[-1] == "--format=value(name)"


def test_resources_requests_a_summary_by_default_and_forwards_all_or_service():
    result = run("./cli.sh", "resources", separate=True)
    assert "0 services, 0 resources" in result.stdout
    assert "compute.googleapis.com/Instance" in Path("search").read_text()
    run("./cli.sh", "resources", "--all")
    assert "--asset-types" not in Path("search").read_text()
    result = run("./cli.sh", "resources", "--service", "compute", separate=True)
    assert r"--asset-types=^compute\.googleapis\.com/.*" in Path("search").read_text()
    assert "No resources found for compute." in result.stdout


def test_resources_rejects_an_empty_service_before_launching_the_container():
    stub(Path("run.sh"), "#!/bin/sh\ntouch launched\n")
    result = run("./cli.sh", "resources", "--service", "", code=2, separate=True)
    assert not result.stdout
    assert not Path("launched").exists()


def test_resources_requires_a_value_for_service_before_launching_the_container():
    result = run("./cli.sh", "resources", "--service", code=None, separate=True)
    assert "run.sh" not in result.stdout.splitlines()


def test_billing_forwards_each_option_to_the_query():
    result = run(
        "./cli.sh", "billing", "--month", "2026-11", "--limit", "5", separate=True
    )
    assert result.stdout.startswith("run.sh\nbq\n--project_id=sample-project\n")
    assert "--parameter=month::202611" in result.stdout.splitlines()
    assert "--parameter=limit:INT64:5" in result.stdout.splitlines()
    result = run("./cli.sh", "billing", separate=True)
    assert "--parameter=month::" in result.stdout.splitlines()
    assert "--parameter=limit:INT64:50" in result.stdout.splitlines()


def test_pubsub_keeps_its_selected_project_and_removes_the_subscription_on_failure():
    topic = "projects/example/topics/events"
    run("./cli.sh", "pubsub", "listen", topic, code=7)
    args = Path("subscription").read_text().splitlines()
    assert args[5:7] == ["--topic", topic]
    assert args[4].startswith("listen-events-")
    assert Path("deleted").read_text().strip() == args[4]


def test_invalid_arguments_fail_before_launching_a_container():
    for args in [
        "login --adc --adc-only",
        "login --yes",
        "pubsub listen",
        "pubsub listen topic extra",
        "sql down --force",
        "sql backup --description",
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
    ]:
        words = args.split()
        result = run("./cli.sh", *words, code=2, separate=True)
        assert not result.stdout
        assert "Error:" in result.stderr


def test_upgrade_check_keeps_empty_and_shell_sensitive_arguments_literal():
    result = run(
        "./cli.sh",
        "sql",
        "upgrade-check",
        "--",
        "",
        "$(touch injected)",
        "*",
        "--help",
        separate=True,
    )
    assert (
        result.stdout
        == sql_prefix()
        + r"""run
--rm
-q
-T
mysql
bash
container/mysql.sh
upgrade-check

$(touch injected)
*
--help"""
    )
    assert not Path("injected").exists()


def test_gke_network_previews_in_python_without_sending_an_update():
    result = run("./cli.sh", "gke", "network", "--dry-run", separate=True)
    assert result.stdout.splitlines() == [
        "Dry run for cluster sample-project/asia-northeast1-a/cluster",
        "Add 192.0.2.10/32",
    ]


def test_upgrade_check_requires_before_mysql_flags_and_forwards_subsequent_separators():
    result = run(
        "./cli.sh",
        "sql",
        "upgrade-check",
        "--target-version=8.4.0",
        code=2,
        separate=True,
    )
    assert not result.stdout
    result = run("./cli.sh", "sql", "upgrade-check", "--help", separate=True)
    assert result.stdout.startswith("Usage: gcp sql upgrade-check".rstrip())
    result = run(
        "./cli.sh",
        "sql",
        "upgrade-check",
        "--",
        "-hfoo",
        "--",
        "--help",
        "two words",
        separate=True,
    )
    assert result.stdout.splitlines()[-4:] == ["-hfoo", "--", "--help", "two words"]
    result = run(
        "./cli.sh", "sql", "upgrade-check", "--", "--", "--help", separate=True
    )
    assert result.stdout.splitlines()[-2:] == ["--", "--help"]


def test_backup_accepts_a_literal_option_like_description():
    run(
        "./cli.sh",
        "sql",
        "backup",
        "--description",
        "--nightly",
        "--location=EU",
        separate=True,
    )
    assert Path("backup").read_text().splitlines()[-2:] == [
        "--description=--nightly",
        "--location=EU",
    ]


def test_backup_rejects_missing_empty_and_repeated_values_before_starting_a_backup():
    stub(Path("run.sh"), "#!/bin/sh\ntouch launched\n")
    for flag in ["--description", "--location"]:
        run("./cli.sh", "sql", "backup", flag, code=2)
        run("./cli.sh", "sql", "backup", flag, "", code=2)
        run("./cli.sh", "sql", "backup", flag, "--help", code=2)
        run("./cli.sh", "sql", "backup", f"{flag}=", flag, "asia", code=2)
        run("./cli.sh", "sql", "backup", flag, "asia", f"{flag}=eu", code=2)
    run("./cli.sh", "sql", "backup", "--description", "--location", code=2)
    run("./cli.sh", "sql", "backup", "--description", "--location", "EU", code=2)
    assert not Path("launched").exists()


def test_duplicate_switches_fail_before_any_external_command_runs():
    stub(Path("run.sh"), "#!/bin/sh\ntouch launched\n")
    shutil.copy2("run.sh", "bin/docker")
    run("./cli.sh", "login", "--adc", "--adc", code=2)
    run("./cli.sh", "gke", "network", "--dry-run", "--dry-run", code=2)
    run("./cli.sh", "sql", "mysql-client", "-8", "-8", code=2)
    run("./cli.sh", "resources", "--all", "--all", code=2)
    run("./cli.sh", "resources", "--service", "run", "--service", "compute", code=2)
    assert not Path("launched").exists()
