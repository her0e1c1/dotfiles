import re
from types import SimpleNamespace

import pytest

from gcp_cli.commands import status

from .fake import FakeCloud, Reply

DOCKER_PS = (
    "docker",
    "ps",
    "--format",
    '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}',
)
AUTH = ("gcloud", "auth", "list", "--filter=status:ACTIVE", "--format=value(account)")
PRINTENV = ("printenv", "HOME", "GOOGLE_APPLICATION_CREDENTIALS")
ADC = ("test", "-s", "/credentials/adc.json")
CONTEXT = (
    "kubectl",
    "config",
    "current-context",
    "--kubeconfig=/home/demo/.kube/targets/foo-dev",
)


def status_line(output, key):
    return "\n".join(
        line for line in output.splitlines() if re.match(f"^(❌|  ) ({key}) ", line)
    )


@pytest.fixture
def docker(monkeypatch):
    fake = FakeCloud()
    fake.reply(*DOCKER_PS, stdout="dev-gcp-foo-prod proxy-sql\n")
    module = SimpleNamespace(
        **vars(status.subprocess)
        | {"run": lambda args, **options: fake.invoke(*args, **options)}
    )
    monkeypatch.setattr(status, "subprocess", module)
    return fake


@pytest.fixture(autouse=True)
def prepare(fake_cloud, docker, home):
    fake_cloud.reply(*AUTH, stdout="\r\n")
    fake_cloud.reply(*PRINTENV, stdout="/home/demo\n/credentials/adc.json\n")
    fake_cloud.reply("test", code=1)
    fake_cloud.reply("kubectl", code=1)
    yield
    for options in fake_cloud.options:
        assert "GCP_TARGET" not in options["env"]
        assert "KUBECONFIG" not in options["env"]


@pytest.fixture
def report(gcp, capsys, monkeypatch):
    def run(**env):
        with monkeypatch.context() as patch:
            for key, value in env.items():
                patch.setenv(key, value)
            assert gcp("status") == 0
        return capsys.readouterr()

    return run


def sign_in(fake_cloud, context):
    fake_cloud.reply(*AUTH, stdout="user@example.com\r\n")
    fake_cloud.reply("test", "-s")
    fake_cloud.reply("kubectl", stdout=f"{context}\r\n")


def configure_all(home):
    (home / ".config/gcp/foo-dev.env").write_text(
        "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n"
        "GOOGLE_CLOUD_PROJECT=demo-project\n"
        "CLUSTER_NAME=demo-cluster\n"
        "LOCATION=asia-northeast1-a\n"
        "INSTANCE_NAME=demo-instance\n"
        "MYSQL_USER=demo-user\n"
        "MYSQL_PWD=demo-secret\n"
    )


def test_without_a_target_the_report_says_to_add_one_and_still_checks_the_sign_in(
    report,
):
    out = report().out
    assert "❌ Target   none exists. Run gcp target add" in status_line(out, "Target")
    assert "nobody is signed in. Run gcp login" in status_line(out, "Sign-in")
    assert "Run gcp login --adc-only" in status_line(out, "ADC")
    assert not status_line(out, "Project|kubectl|SQL services")


def test_with_a_target_file_but_none_selected_the_report_says_to_select_one(
    report, home
):
    configure_all(home)
    assert "none selected. Run gcp use" in status_line(report().out, "Target")


def test_a_selected_target_without_a_file_says_how_to_add_it(report):
    out = report(GCP_TARGET="foo-dev").out
    assert (
        "foo-dev, but ~/.config/gcp/foo-dev.env is missing. Run gcp target add foo-dev"
        in status_line(out, "Target")
    )
    assert not status_line(out, "Project|kubectl")
    out = report(GCP_TARGET="../escape").out
    assert "../escape is not a valid name. Run gcp use" in status_line(out, "Target")


def test_invalid_utf_8_in_the_target_leaves_independent_diagnostics_available_and_private(
    report, home
):
    configure_all(home)
    with (home / ".config/gcp/foo-dev.env").open("ab") as stream:
        stream.write(b"MYSQL_PWD=private\xff\n")
    result = report(GCP_TARGET="foo-dev")
    assert (
        "cannot decode ~/.config/gcp/foo-dev.env. Save the file as UTF-8"
        in status_line(result.out, "Target")
    )
    assert "running" in status_line(result.out, "Docker")
    assert "Run gcp login" in status_line(result.out, "Sign-in")
    assert "Run gcp login --adc-only" in status_line(result.out, "ADC")
    assert not result.err
    assert "private" not in result.out
    assert "demo-secret" not in result.out
    assert not status_line(result.out, "Project|kubectl|SQL services")


def test_a_target_without_read_permissions_still_reports_the_docker_and_sign_in_checks(
    report, home
):
    configure_all(home)
    (home / ".config/gcp/foo-dev.env").chmod(0)
    result = report(GCP_TARGET="foo-dev")
    assert (
        "cannot read ~/.config/gcp/foo-dev.env. Check file permissions"
        in status_line(result.out, "Target")
    )
    assert "running" in status_line(result.out, "Docker")
    assert "Run gcp login" in status_line(result.out, "Sign-in")
    assert not result.err
    assert "demo-secret" not in result.out
    assert not status_line(result.out, "Project|kubectl|SQL services")


def test_a_complete_setup_shows_what_the_commands_act_on_with_no_fix_and_no_secret(
    report, home, fake_cloud, docker
):
    configure_all(home)
    sign_in(fake_cloud, "gke_demo-project_asia-northeast1-a_demo-cluster")
    docker.reply(
        *DOCKER_PS,
        stdout="dev-gcp-foo-dev proxy-sql\ndev-gcp-foo-dev adminer\ndev-gcp-foo-prod mysql\n",
    )
    assert (
        report(GCP_TARGET="foo-dev").out
        == """   Target          foo-dev
   Project         demo-project
   Cluster keys    CLUSTER_NAME LOCATION set
   Cloud SQL keys  LOCATION INSTANCE_NAME set
   MySQL keys      MYSQL_USER MYSQL_PWD set
   Docker          running
   Sign-in         user@example.com
   ADC             application default credentials exist
   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster
   SQL services    adminer proxy-sql
"""
    )
    assert fake_cloud.calls == [AUTH, PRINTENV, ADC, CONTEXT]
    assert docker.calls == [DOCKER_PS]


def test_a_location_alone_does_not_require_a_gke_cluster_or_cloud_sql_instance(
    report, home
):
    (home / ".config/gcp/foo-dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=demo-project\nLOCATION=asia-northeast1\n"
    )
    out = report(GCP_TARGET="foo-dev").out
    assert "not set, which only gcp gke auth and gcp gke network need" in status_line(
        out, "Cluster keys"
    )
    assert "not set, which only gcp sql commands need" in status_line(
        out, "Cloud SQL keys"
    )
    assert "   kubectl         no context" in status_line(out, "kubectl").splitlines()


def test_the_report_names_missing_keys_and_keeps_their_values_private(report, home):
    (home / ".config/gcp/foo-dev.env").write_text(
        "MYSQL_PWD=demo-secret\n"
        "MYSQL_USER=demo-user\n"
        "CLUSTER_NAME=demo-cluster\n"
        "INSTANCE_NAME=demo-instance\n"
    )
    result = report(GCP_TARGET="foo-dev")
    out = result.out
    assert (
        "❌ Project         GOOGLE_CLOUD_PROJECT is not set. Edit ~/.config/gcp/foo-dev.env"
        in status_line(out, "Project").splitlines()
    )
    assert (
        "❌ Cluster keys    LOCATION missing. Edit ~/.config/gcp/foo-dev.env"
        in status_line(out, "Cluster keys").splitlines()
    )
    assert (
        "❌ Cloud SQL keys  LOCATION missing. Edit ~/.config/gcp/foo-dev.env"
        in status_line(out, "Cloud SQL keys").splitlines()
    )
    assert "MYSQL_USER MYSQL_PWD set" in status_line(out, "MySQL keys")
    assert "   kubectl         no context" in status_line(out, "kubectl").splitlines()
    assert "none running" in status_line(out, "SQL services")
    assert not re.search(
        "demo-secret|demo-user|demo-cluster|demo-instance", out + result.err
    )


def test_the_report_treats_empty_values_as_missing_and_checks_exact_key_names(
    report, home
):
    (home / ".config/gcp/foo-dev.env").write_text(
        "MYSQL_USER=me\nMYSQL_PWD=\nOLD_MYSQL_PWD=secret\n"
    )
    result = report(GCP_TARGET="foo-dev")
    assert "MYSQL_PWD missing. Edit ~/.config/gcp/foo-dev.env" in status_line(
        result.out, "MySQL keys"
    )
    assert "secret" not in result.out + result.err


def test_the_report_shows_the_target_project_even_with_a_shell_override(report, home):
    configure_all(home)
    out = report(GCP_TARGET="foo-dev", CLOUDSDK_CORE_PROJECT="staging").out
    assert "   Project         demo-project" in status_line(out, "Project").splitlines()


def test_a_missing_kubectl_context_or_a_host_kubeconfig_has_its_fix(report, home):
    configure_all(home)
    out = report(GCP_TARGET="foo-dev").out
    assert "no context. Run gcp gke auth" in status_line(out, "kubectl")
    out = report(GCP_TARGET="foo-dev", KUBECONFIG="/tmp/kubeconfig").out
    assert "KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG" in status_line(
        out, "kubectl"
    )


def test_unavailable_services_stop_the_report_before_sign_in_checks(
    report, home, fake_cloud, docker
):
    configure_all(home)
    docker.reply(*DOCKER_PS, stderr="Cannot connect to the Docker daemon\n", code=1)
    result = report(GCP_TARGET="foo-dev")
    assert (
        "unreachable, so the sign-in, kubectl and SQL services are unknown. Start Docker"
        in status_line(result.out, "Docker")
    )
    assert "Cannot connect to the Docker daemon" in result.err
    assert not status_line(result.out, "Sign-in|kubectl")
    assert not fake_cloud.calls


def test_a_missing_docker_program_is_reported_as_unreachable(report, monkeypatch):
    def missing(args, **options):
        raise FileNotFoundError(2, "No such file or directory", args[0])

    monkeypatch.setattr(status.subprocess, "run", missing)
    result = report()
    assert "unreachable" in status_line(result.out, "Docker")
    assert "No such file or directory: 'docker'" in result.err


def test_a_failed_probe_is_reported_with_its_error(report, fake_cloud):
    fake_cloud.handlers.clear()
    fake_cloud.on(
        handler=lambda args, options: Reply(
            "account=partial\n", 1, "pulling image\npull access denied\n"
        )
    )
    assert report().out == (
        "❌ Target  none exists. Run gcp target add\n"
        "   Docker  running, but the gcloud container failed: pull access denied\n"
    )


def test_the_probe_ignores_host_settings_and_the_report_reads_crlf_output(
    report, home, fake_cloud
):
    configure_all(home)
    sign_in(fake_cloud, "demo-context")
    out = report(GCP_TARGET="foo-dev", KUBECONFIG="/tmp/kubeconfig").out
    assert (
        "   Sign-in         user@example.com"
        in status_line(out, "Sign-in").splitlines()
    )
    assert (
        "   ADC             application default credentials exist"
        in status_line(out, "ADC").splitlines()
    )
    assert (
        "❌ kubectl         demo-context, but KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG"
        in status_line(out, "kubectl").splitlines()
    )
