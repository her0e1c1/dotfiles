import json
import subprocess
from pathlib import Path

import pytest

from gcp_cli.workers.status import probe


@pytest.fixture
def report(cli, commands):
    def show(*, account="", adc=False, context="", services="", **env):
        commands.reset_mock()
        commands.side_effect = [
            subprocess.CompletedProcess([], 0, services),
            subprocess.CompletedProcess(
                [], 0, json.dumps({"account": account, "adc": adc, "context": context})
            ),
        ]
        result = cli("status", env=env)
        docker, worker = commands.call_args_list
        assert docker.args[0][:3] == ["docker", "ps", "--format"]
        assert worker.kwargs["env"]["GCP_TARGET"] == ""
        assert "KUBECONFIG" not in worker.kwargs["env"]
        assert worker.kwargs["stdin"] == subprocess.DEVNULL
        assert result.stderr == ""
        return result.stdout

    return show


@pytest.fixture
def configured(target_env):
    target_env.write_text(
        '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\nGOOGLE_CLOUD_PROJECT="demo-project"\n'
        "CLUSTER_NAME=demo-cluster\nGKE_LOCATION=asia-northeast1-a\nDEFAULT_LOCATION=asia-northeast1\n"
        "INSTANCE_NAME=demo-instance\nMYSQL_USER=demo-user\nMYSQL_PWD=demo-secret\n"
    )


def test_without_targets_still_reports_shared_credentials(report, commands):
    output = report()
    assert "❌ Target   none exists. Run gcp target add" in output
    assert "nobody is signed in. Run gcp login" in output
    assert "Run gcp login_adc" in output
    assert all(label not in output for label in ("Project", "kubectl", "SQL services"))
    assert commands.call_args.args[0][-1] == ""


def test_unselected_target(report, configured):
    assert "none selected. Run gcp use" in report(GCP_TARGET="")


@pytest.mark.parametrize(
    ("name", "fix"),
    [
        (
            "foo-dev",
            "foo-dev, but ~/.config/gcp/foo-dev.env is missing. Run gcp target add foo-dev",
        ),
        ("../escape", "../escape is not a valid name. Run gcp use"),
    ],
)
def test_missing_and_invalid_targets_show_fixes_without_reading_kubeconfig(
    report, commands, name, fix
):
    output = report(GCP_TARGET=name)
    assert fix in output
    assert "Project" not in output and "kubectl" not in output
    assert commands.call_args.args[0][-1] == ""


def test_complete_report_scopes_services_and_does_not_print_secrets(report, commands, configured):
    output = report(
        account="user@example.com",
        adc=True,
        context="gke_demo-project_asia-northeast1-a_demo-cluster",
        services="dev-gcp-dev proxy-sql\ndev-gcp-dev adminer\ndev-gcp-dev-batch mysql\n",
    )
    assert output == (
        "   Target          dev\n"
        "   Project         demo-project\n"
        "   Cluster keys    CLUSTER_NAME GKE_LOCATION set\n"
        "   Cloud SQL keys  DEFAULT_LOCATION INSTANCE_NAME set\n"
        "   MySQL keys      MYSQL_USER MYSQL_PWD set\n"
        "   Docker          running\n"
        "   Sign-in         user@example.com\n"
        "   ADC             application default credentials exist\n"
        "   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster\n"
        "   SQL services    adminer proxy-sql\n"
    )
    assert commands.call_args.args[0][-2:] == ("src.gcp_cli.workers.status", "dev")


def test_missing_keys_are_reported_without_private_values(report, target_env):
    target_env.write_text(
        "MYSQL_PWD=demo-secret\nexport MYSQL_USER=demo-user\nGKE_LOCATION=asia-northeast1-a\n"
    )
    output = report(services="dev-gcp-prod proxy-sql\n")
    assert (
        "❌ Project         GOOGLE_CLOUD_PROJECT is not set. Edit ~/.config/gcp/dev.env" in output
    )
    assert "CLUSTER_NAME missing. Edit ~/.config/gcp/dev.env" in output
    assert "not set, which only the sql- tasks need" in output
    assert "MYSQL_USER MYSQL_PWD set" in output
    assert "   kubectl         no context\n" in output
    assert "none running" in output
    assert all(value not in output for value in ("demo-secret", "demo-user", "asia-northeast1"))


def test_last_project_assignment_and_shell_override(report, target_env):
    target_env.write_text(
        "GOOGLE_CLOUD_PROJECT=old-project\nexport GOOGLE_CLOUD_PROJECT='new-project' # selected\ntouch executed\n"
    )
    assert "   Project         new-project\n" in report()
    assert not Path("executed").exists()
    assert "staging, from CLOUDSDK_CORE_PROJECT in this shell" in report(
        CLOUDSDK_CORE_PROJECT="staging"
    )


def test_missing_context_and_exported_kubeconfig_have_distinct_fixes(report, configured):
    assert "no context. Run gcp gke" in report()
    assert "KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG" in report(
        KUBECONFIG="/tmp/kubeconfig"
    )


def test_docker_offline_skips_probe(cli, commands, configured):
    commands.side_effect = subprocess.CalledProcessError(1, "docker")
    result = cli("status")
    assert (
        "unreachable, so the sign-in, kubectl and SQL services are unknown. Start Docker"
        in result.stdout
    )
    assert "Sign-in" not in result.stdout and "kubectl " not in result.stdout.split("Docker")[0]
    commands.assert_called_once()


def test_failed_probe_prints_last_diagnostic(cli, commands):
    commands.side_effect = [
        subprocess.CompletedProcess([], 0, ""),
        subprocess.CompletedProcess([], 1, "", "pulling\npull access denied\n"),
    ]
    result = cli("status")
    assert "running, but the gcloud container failed: pull access denied" in result.stdout
    assert "pulling" not in result.stdout


@pytest.mark.parametrize("empty_file", [False, True])
def test_probe_checks_active_account_and_nonempty_credentials(
    monkeypatch, commands, tmp_path, empty_file
):
    credentials = tmp_path / "application_default_credentials.json"
    if empty_file:
        credentials.touch()
    monkeypatch.setenv("GOOGLE_APPLICATION_CREDENTIALS", str(credentials))
    commands.side_effect = [
        subprocess.CompletedProcess([], 0, ""),
        subprocess.CompletedProcess([], 1, "wrong"),
    ]
    assert probe("foo-dev") == {"account": "", "adc": False, "context": ""}
    account, context = commands.call_args_list
    assert account.args[0] == [
        "gcloud",
        "auth",
        "list",
        "--filter=status:ACTIVE",
        "--format=value(account)",
    ]
    assert context.args[0] == ["kubectl", "config", "current-context"]


def test_probe_reads_only_the_named_targets_kubeconfig(monkeypatch, commands, tmp_path):
    credentials = tmp_path / "application_default_credentials.json"
    credentials.write_text("{}")
    monkeypatch.setenv("GOOGLE_APPLICATION_CREDENTIALS", str(credentials))
    monkeypatch.setenv("KUBECONFIG", "/wrong")
    account = subprocess.CompletedProcess([], 0, "user@example.com\n")
    commands.side_effect = [account, subprocess.CompletedProcess([], 0, "dev-context\n"), account]
    assert probe("foo-dev") == {
        "account": "user@example.com",
        "adc": True,
        "context": "dev-context",
    }
    assert commands.call_args.kwargs["env"]["KUBECONFIG"] == str(
        Path.home() / ".kube/targets/foo-dev"
    )
    assert probe("") == {"account": "user@example.com", "adc": True}
    assert commands.call_count == 3
