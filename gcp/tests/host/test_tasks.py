import shutil
from pathlib import Path

import pytest

from ..support import run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli, stub_cloud):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text("LOCATION=asia-northeast1-a\n")
    for tool in ["cloud", "bin/docker"]:
        stub(Path(tool), f'#!/bin/sh\necho {tool!s}\nprintf "%s\\n" "$@"\n')


def test_login_signs_in_to_the_cli_and_login_adc_only_sets_application_default_credentials():
    result = run("gcp", "login", separate=True)
    assert not result.stderr
    assert result.stdout == "cloud\ngcloud\nauth\nlogin\n--no-launch-browser"
    result = run("gcp", "login", "--adc-only", separate=True)
    assert (
        result.stdout
        == "cloud\ngcloud\nauth\napplication-default\nlogin\n--no-launch-browser"
    )


def test_login_adc_signs_in_to_the_cli_and_then_sets_application_default_credentials():
    result = run("gcp", "login", "--adc", separate=True)
    assert (
        result.stdout
        == r"""cloud
gcloud
auth
login
--no-launch-browser
cloud
gcloud
auth
application-default
login
--no-launch-browser"""
    )


def test_login_adc_stops_when_the_cli_sign_in_fails():
    stub(Path("cloud"), '#!/bin/sh\necho "$2 $3"\nexit 3\n')
    result = run("gcp", "login", "--adc", code=3, separate=True)
    assert result.stdout == "auth login"


def test_dev_opens_bash_in_the_directory_it_is_called_from_and_returns_its_status(
    monkeypatch,
):
    Path("my work").mkdir(parents=True, exist_ok=True)
    stub(Path("cloud"), '#!/bin/sh\nprintf "%s\\n" "$PWD" "$@"\nexit 3\n')
    monkeypatch.chdir("my work")
    result = run("gcp", "dev", code=3, separate=True)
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
    result = run("gcp", "sql", "adminer", separate=True)
    assert result.stdout == "Adminer: http://127.0.0.1:12345/"
    prefix = f"asia-northeast1 compose -p dev-gcp-dev --env-file {Path.home()}/.config/gcp/dev.env -f compose.sql.yaml"
    assert (
        Path("calls").read_text()
        == f"{prefix} up -d --wait --force-recreate adminer\n{prefix} port adminer 8080"
        + "\n"
    )


def test_sql_backup_forwards_the_location_and_description_as_separate_arguments():
    result = run(
        "gcp",
        "sql",
        "backup",
        "--description",
        "before release",
        "--location",
        "asia",
        separate=True,
    )
    assert (
        result.stdout
        == r"""cloud
src/container/mysql.py
backup
--description=before release
--location=asia"""
    )
    result = run("gcp", "sql", "backup", separate=True)
    assert result.stdout == "cloud\nsrc/container/mysql.py\nbackup"


def test_resources_requests_a_summary_by_default_and_forwards_all_or_service():
    result = run("gcp", "resources", separate=True)
    assert result.stdout == "cloud\nsrc/container/resources.py"
    result = run("gcp", "resources", "--all", separate=True)
    assert result.stdout == "cloud\nsrc/container/resources.py\n--all"
    result = run("gcp", "resources", "--service", "compute", separate=True)
    assert result.stdout == "cloud\nsrc/container/resources.py\n--service=compute"


def test_resources_rejects_an_empty_service_before_launching_the_container():
    stub(Path("cloud"), "#!/bin/sh\ntouch launched\n")
    result = run("gcp", "resources", "--service", "", code=2, separate=True)
    assert not result.stdout
    assert not Path("launched").exists()


def test_resources_requires_a_value_for_service_before_launching_the_container():
    result = run("gcp", "resources", "--service", code=None, separate=True)
    assert "cloud" not in result.stdout.splitlines()


def test_billing_forwards_each_option_to_the_query():
    result = run("gcp", "billing", "--month", "2026-11", "--limit", "5", separate=True)
    assert (
        result.stdout
        == "cloud\nsrc/container/billing.py\ncosts\n--month=2026-11\n--limit=5"
    )
    result = run("gcp", "billing", separate=True)
    assert result.stdout == "cloud\nsrc/container/billing.py\ncosts"


def test_pubsub_listen_passes_one_topic_to_its_script():
    result = run(
        "gcp", "pubsub", "listen", "projects/example/topics/events", separate=True
    )
    assert (
        result.stdout
        == "cloud\nsrc/container/pubsub.py\nprojects/example/topics/events"
    )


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
        result = run("gcp", *words, code=2, separate=True)
        assert not result.stdout
        assert "Error:" in result.stderr


def test_gke_network_passes_the_preview_flag_to_the_container():
    result = run("gcp", "gke", "network", "--dry-run", separate=True)
    assert result.stdout == "cloud\nsrc/container/gke.py\nnetwork\n--dry-run"


def test_backup_accepts_a_literal_option_like_description():
    result = run(
        "gcp",
        "sql",
        "backup",
        "--description",
        "--nightly",
        "--location=EU",
        separate=True,
    )
    assert result.stdout.splitlines()[-2:] == [
        "--description=--nightly",
        "--location=EU",
    ]


def test_backup_rejects_missing_empty_and_repeated_values_before_starting_a_backup():
    stub(Path("cloud"), "#!/bin/sh\ntouch launched\n")
    for flag in ["--description", "--location"]:
        run("gcp", "sql", "backup", flag, code=2)
        run("gcp", "sql", "backup", flag, "", code=2)
        run("gcp", "sql", "backup", flag, "--help", code=2)
        run("gcp", "sql", "backup", f"{flag}=", flag, "asia", code=2)
        run("gcp", "sql", "backup", flag, "asia", f"{flag}=eu", code=2)
    run("gcp", "sql", "backup", "--description", "--location", code=2)
    run("gcp", "sql", "backup", "--description", "--location", "EU", code=2)
    assert not Path("launched").exists()


def test_duplicate_switches_fail_before_any_external_command_runs():
    stub(Path("cloud"), "#!/bin/sh\ntouch launched\n")
    shutil.copy2("cloud", "bin/docker")
    run("gcp", "login", "--adc", "--adc", code=2)
    run("gcp", "gke", "network", "--dry-run", "--dry-run", code=2)
    run("gcp", "sql", "mysql-client", "-8", "-8", code=2)
    run("gcp", "resources", "--all", "--all", code=2)
    run("gcp", "resources", "--service", "run", "--service", "compute", code=2)
    assert not Path("launched").exists()
