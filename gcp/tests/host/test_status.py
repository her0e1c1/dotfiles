import re
from pathlib import Path

import pytest

from ..support import run, stub


def status_line(output, key):
    return "\n".join(
        line for line in output.splitlines() if re.match(f"^(❌|  ) ({key}) ", line)
    )


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    monkeypatch.delenv("GCP_TARGET", raising=False)
    monkeypatch.delenv("KUBECONFIG", raising=False)
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    monkeypatch.setenv("ACCOUNT", "")
    monkeypatch.setenv("ADC", "no")
    monkeypatch.setenv("CONTEXT", "")
    stub(
        Path("run.sh"),
        r"""#!/bin/sh
test -z "$GCP_TARGET" && test -z "${KUBECONFIG+x}" || exit 1
echo "$*" >>launched
case "$1" in
  gcloud) printf '%s\r\n' "$ACCOUNT" ;;
  printenv) printf '/root\n/config/gcloud/application_default_credentials.json\n' ;;
  test) [ "$ADC" = yes ] ;;
  kubectl) [ -n "$CONTEXT" ] && printf '%s\r\n' "$CONTEXT" ;;
  *) exit 99 ;;
esac
""",
    )
    monkeypatch.setenv("SERVICES", "dev-gcp-foo-prod proxy-sql")
    stub(Path("bin/docker"), '#!/bin/sh\nprintf "%s %s\\n" $SERVICES\n')


def configure_all():
    (Path.home() / ".config/gcp/foo-dev.env").write_text(
        "# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n"
    )
    with (Path.home() / ".config/gcp/foo-dev.env").open("a") as stream:
        stream.write(r"""GOOGLE_CLOUD_PROJECT="demo-project"
CLUSTER_NAME=demo-cluster
LOCATION=asia-northeast1-a
INSTANCE_NAME=demo-instance
MYSQL_USER=demo-user
MYSQL_PWD=demo-secret
""")


def test_without_a_target_the_report_says_to_add_one_and_still_checks_the_sign_in():
    result = run("./cli.sh", "status", separate=True)
    assert "❌ Target   none exists. Run gcp target add" in status_line(
        result.stdout, "Target"
    )
    assert "nobody is signed in. Run gcp login" in status_line(result.stdout, "Sign-in")
    assert "Run gcp login --adc-only" in status_line(result.stdout, "ADC")
    assert not status_line(result.stdout, "Project|kubectl|SQL services")


def test_with_a_target_file_but_none_selected_the_report_says_to_select_one():
    configure_all()
    result = run("./cli.sh", "status", separate=True)
    assert "none selected. Run gcp use" in status_line(result.stdout, "Target")


def test_a_selected_target_without_a_file_says_how_to_add_it():
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "foo-dev, but ~/.config/gcp/foo-dev.env is missing. Run gcp target add foo-dev"
        in status_line(result.stdout, "Target")
    )
    assert not status_line(result.stdout, "Project|kubectl")
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="../escape")
    assert "../escape is not a valid name. Run gcp use" in status_line(
        result.stdout, "Target"
    )


def test_invalid_utf_8_in_the_target_leaves_independent_diagnostics_available_and_private():
    configure_all()
    with (Path.home() / ".config/gcp/foo-dev.env").open("ab") as stream:
        stream.write(b"MYSQL_PWD=private\xff\n")
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "cannot decode ~/.config/gcp/foo-dev.env. Save the file as UTF-8"
        in status_line(result.stdout, "Target")
    )
    assert "running" in status_line(result.stdout, "Docker")
    assert "Run gcp login" in status_line(result.stdout, "Sign-in")
    assert "Run gcp login --adc-only" in status_line(result.stdout, "ADC")
    assert not result.stderr
    assert "private" not in result.stdout
    assert "demo-secret" not in result.stdout
    assert not status_line(result.stdout, "Project|kubectl|SQL services")


def test_a_target_without_read_permissions_still_reports_the_docker_and_sign_in_checks():
    configure_all()
    (Path.home() / ".config/gcp/foo-dev.env").chmod(0)
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "cannot read ~/.config/gcp/foo-dev.env. Check file permissions"
        in status_line(result.stdout, "Target")
    )
    assert "running" in status_line(result.stdout, "Docker")
    assert "Run gcp login" in status_line(result.stdout, "Sign-in")
    assert not result.stderr
    assert "demo-secret" not in result.stdout
    assert not status_line(result.stdout, "Project|kubectl|SQL services")


def test_a_complete_setup_shows_what_the_commands_act_on_with_no_fix_and_no_secret(
    monkeypatch,
):
    configure_all()
    monkeypatch.setenv("ACCOUNT", "user@example.com")
    monkeypatch.setenv("ADC", "yes")
    monkeypatch.setenv("CONTEXT", "gke_demo-project_asia-northeast1-a_demo-cluster")
    monkeypatch.setenv(
        "SERVICES",
        "dev-gcp-foo-dev proxy-sql dev-gcp-foo-dev adminer dev-gcp-foo-prod mysql",
    )
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        result.stdout
        == r"""   Target          foo-dev
   Project         demo-project
   Cluster keys    CLUSTER_NAME LOCATION set
   Cloud SQL keys  LOCATION INSTANCE_NAME set
   MySQL keys      MYSQL_USER MYSQL_PWD set
   Docker          running
   Sign-in         user@example.com
   ADC             application default credentials exist
   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster
   SQL services    adminer proxy-sql"""
    )
    assert Path("launched").read_text().splitlines() == [
        "gcloud auth list --filter=status:ACTIVE --format=value(account)",
        "printenv HOME GOOGLE_APPLICATION_CREDENTIALS",
        "test -s /config/gcloud/application_default_credentials.json",
        "kubectl config current-context --kubeconfig=/root/.kube/targets/foo-dev",
    ]


def test_a_location_alone_does_not_require_a_gke_cluster_or_cloud_sql_instance():
    (Path.home() / ".config/gcp/foo-dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=demo-project\nLOCATION=asia-northeast1\n"
    )
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert "not set, which only gcp gke auth and gcp gke network need" in status_line(
        result.stdout, "Cluster keys"
    )
    assert "not set, which only gcp sql commands need" in status_line(
        result.stdout, "Cloud SQL keys"
    )
    assert (
        "   kubectl         no context"
        in status_line(result.stdout, "kubectl").splitlines()
    )


def test_the_report_names_missing_keys_and_keeps_their_values_private():
    (Path.home() / ".config/gcp/foo-dev.env").write_text(r"""MYSQL_PWD=demo-secret
export MYSQL_USER=demo-user
CLUSTER_NAME=demo-cluster
INSTANCE_NAME=demo-instance
""")
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "❌ Project         GOOGLE_CLOUD_PROJECT is not set. Edit ~/.config/gcp/foo-dev.env"
        in status_line(result.stdout, "Project").splitlines()
    )
    assert (
        "❌ Cluster keys    LOCATION missing. Edit ~/.config/gcp/foo-dev.env"
        in status_line(result.stdout, "Cluster keys").splitlines()
    )
    assert (
        "❌ Cloud SQL keys  LOCATION missing. Edit ~/.config/gcp/foo-dev.env"
        in status_line(result.stdout, "Cloud SQL keys").splitlines()
    )
    assert "MYSQL_USER MYSQL_PWD set" in status_line(result.stdout, "MySQL keys")
    assert (
        "   kubectl         no context"
        in status_line(result.stdout, "kubectl").splitlines()
    )
    assert "none running" in status_line(result.stdout, "SQL services")
    assert not re.search(
        "demo-secret|demo-user|demo-cluster|demo-instance",
        result.stdout + result.stderr,
        re.MULTILINE,
    )


def test_the_report_treats_empty_values_as_missing_and_checks_exact_key_names():
    (Path.home() / ".config/gcp/foo-dev.env").write_text(
        'MYSQL_USER=me\nMYSQL_PWD=old\nMYSQL_PWD=""\nOLD_MYSQL_PWD=secret\n'
    )
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert "MYSQL_PWD missing. Edit ~/.config/gcp/foo-dev.env" in status_line(
        result.stdout, "MySQL keys"
    )
    assert "secret" not in f"{result.stdout}{result.stderr}"


def test_the_report_reads_the_last_project_assignment_without_running_the_target_file():
    (
        Path.home() / ".config/gcp/foo-dev.env"
    ).write_text(r"""GOOGLE_CLOUD_PROJECT=old-project
export GOOGLE_CLOUD_PROJECT='new-project' # selected
touch executed
""")
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "   Project         new-project"
        in status_line(result.stdout, "Project").splitlines()
    )
    assert not Path("executed").exists()


def test_the_report_shows_the_project_that_the_shell_exports_instead_of_the_one_of_the_target():
    configure_all()
    result = run(
        "./cli.sh",
        "status",
        separate=True,
        GCP_TARGET="foo-dev",
        CLOUDSDK_CORE_PROJECT="staging",
    )
    assert (
        "   Project         staging, from CLOUDSDK_CORE_PROJECT in this shell"
        in status_line(result.stdout, "Project").splitlines()
    )


def test_a_missing_kubectl_context_or_a_host_kubeconfig_has_its_fix():
    configure_all()
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert "no context. Run gcp gke auth" in status_line(result.stdout, "kubectl")
    result = run(
        "./cli.sh",
        "status",
        separate=True,
        GCP_TARGET="foo-dev",
        KUBECONFIG="/tmp/kubeconfig",
    )
    assert "KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG" in status_line(
        result.stdout, "kubectl"
    )


def test_with_docker_not_running_the_report_says_so_and_starts_no_container():
    configure_all()
    stub(
        Path("bin/docker"),
        '#!/bin/sh\necho "Cannot connect to the Docker daemon" >&2\nexit 1\n',
    )
    result = run("./cli.sh", "status", separate=True, GCP_TARGET="foo-dev")
    assert (
        "unreachable, so the sign-in, kubectl and SQL services are unknown. Start Docker"
        in status_line(result.stdout, "Docker")
    )
    assert "Cannot connect to the Docker daemon" in result.stderr
    assert not status_line(result.stdout, "Sign-in|kubectl")
    assert not Path("launched").exists()


def test_a_failed_probe_is_reported_with_its_error():
    stub(
        Path("run.sh"),
        r"""#!/bin/sh
echo "account=partial"
echo "pulling image" >&2
echo "pull access denied" >&2
exit 1
""",
    )
    result = run("./cli.sh", "status", separate=True)
    assert (
        result.stdout
        == "❌ Target  none exists. Run gcp target add\n   Docker  running, but the gcloud container failed: pull access denied"
    )


def test_the_probe_ignores_host_settings_and_the_report_reads_crlf_output(monkeypatch):
    configure_all()
    monkeypatch.setenv("ACCOUNT", "user@example.com")
    monkeypatch.setenv("ADC", "yes")
    monkeypatch.setenv("CONTEXT", "demo-context")
    result = run(
        "./cli.sh",
        "status",
        separate=True,
        GCP_TARGET="foo-dev",
        KUBECONFIG="/tmp/kubeconfig",
    )
    assert (
        "   Sign-in         user@example.com"
        in status_line(result.stdout, "Sign-in").splitlines()
    )
    assert (
        "   ADC             application default credentials exist"
        in status_line(result.stdout, "ADC").splitlines()
    )
    assert (
        "❌ kubectl         demo-context, but KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG"
        in status_line(result.stdout, "kubectl").splitlines()
    )
