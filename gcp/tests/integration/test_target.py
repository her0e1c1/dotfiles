import os
import shlex
from pathlib import Path

import pytest

from gcp_cli.target import read_target

from ..support import BIN, CLOUD, ROOT, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(scratch_docker, monkeypatch):
    monkeypatch.delenv("GCP_TARGET", raising=False)
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    monkeypatch.delenv("CLOUDSDK_ACTIVE_CONFIG_NAME", raising=False)
    Path(".config/gcp").mkdir(parents=True, exist_ok=True)
    Path(".config/gcp/foo-dev.env").write_text(r"""GOOGLE_CLOUD_PROJECT="dev-project"
COMPOSE_PROJECT_NAME=other
CLOUDSDK_CORE_PROJECT=other-project
""")
    Path(".config/gcp/foo-prod.env").write_text("GOOGLE_CLOUD_PROJECT=prod-project\n")


def test_the_launcher_in_the_tests_mounts_scratch_space_in_place_of_the_sign_in_and_kubeconfig():
    result = run(
        CLOUD,
        "awk",
        "$2 ~ /^\\/(config\\/gcloud|root\\/\\.kube)$/ { print $2, $3 }",
        "/proc/mounts",
        separate=True,
    )
    assert sorted(result.stdout.splitlines()) == [
        "/config/gcloud tmpfs",
        "/root/.kube tmpfs",
    ]


def test_status_reports_the_empty_scratch_credentials_through_the_launcher():
    result = run(
        ROOT / ".venv/bin/python",
        "-E",
        ROOT / "src",
        "gcp",
        "status",
        separate=True,
        GCP_TARGET="foo-dev",
    )
    assert "dev-project" in result.stdout
    assert "nobody is signed in" in result.stdout
    assert "no application default credentials" in result.stdout
    assert "no context" in result.stdout


def test_each_target_selects_its_own_project_and_kubeconfig(monkeypatch):
    monkeypatch.setenv("GOOGLE_CLOUD_PROJECT", "wrong-project")
    result = run(
        CLOUD,
        "printenv",
        "CLOUDSDK_CORE_PROJECT",
        "KUBECONFIG",
        separate=True,
        GCP_TARGET="foo-dev",
    )
    assert result.stdout.splitlines() == ["dev-project", "/root/.kube/targets/foo-dev"]
    result = run(
        CLOUD,
        "printenv",
        "CLOUDSDK_CORE_PROJECT",
        "KUBECONFIG",
        separate=True,
        GCP_TARGET="foo-prod",
    )
    assert result.stdout.splitlines() == [
        "prod-project",
        "/root/.kube/targets/foo-prod",
    ]


def test_two_targets_with_the_same_project_keep_their_own_kubeconfig_and_settings():
    Path(".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=shared-project\nCLUSTER_NAME=main\n"
    )
    Path(".config/gcp/dev-batch.env").write_text(
        "GOOGLE_CLOUD_PROJECT=shared-project\nCLUSTER_NAME=batch\n"
    )
    result = run(
        CLOUD,
        "printenv",
        "CLOUDSDK_CORE_PROJECT",
        "KUBECONFIG",
        "CLUSTER_NAME",
        separate=True,
        GCP_TARGET="dev",
    )
    assert result.stdout.splitlines() == [
        "shared-project",
        "/root/.kube/targets/dev",
        "main",
    ]
    result = run(
        CLOUD,
        "printenv",
        "CLOUDSDK_CORE_PROJECT",
        "KUBECONFIG",
        "CLUSTER_NAME",
        separate=True,
        GCP_TARGET="dev-batch",
    )
    assert result.stdout.splitlines() == [
        "shared-project",
        "/root/.kube/targets/dev-batch",
        "batch",
    ]


def test_a_target_without_a_project_stops_and_says_how_to_set_it_even_when_the_shell_exports_one():
    Path(".config/gcp/dev.env").touch()
    result = run(
        BIN / "gcloud",
        "version",
        code=2,
        separate=True,
        GOOGLE_CLOUD_PROJECT="wrong-project",
        GCP_TARGET="dev",
    )
    assert (
        "GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit" in result.stderr
    )


@pytest.mark.parametrize(
    "lines",
    [
        "GOOGLE_CLOUD_PROJECT=old-project\nGOOGLE_CLOUD_PROJECT=demo-project",
        'GOOGLE_CLOUD_PROJECT="demo-project" # shared',
        "export GOOGLE_CLOUD_PROJECT = 'demo-project'\r",
        "GOOGLE_CLOUD_PROJECT=demo-project\n# GOOGLE_CLOUD_PROJECT=old-project",
    ],
)
def test_the_launcher_reads_the_project_as_the_host_commands_do(lines):
    path = Path(".config/gcp/dev.env")
    path.write_text(lines)
    result = run(
        CLOUD, "printenv", "CLOUDSDK_CORE_PROJECT", separate=True, GCP_TARGET="dev"
    )
    assert result.stdout == "demo-project"
    assert read_target(path).project == "demo-project"


def test_without_a_target_the_launcher_ignores_exported_target_settings():
    result = run(
        CLOUD, "printenv", separate=True, DELETE_ENABLED="ON", LOCATION="wrong-zone"
    )
    assert "DELETE_ENABLED=" not in result.stdout
    assert "LOCATION=" not in result.stdout


def test_a_target_passes_its_script_settings_and_ignores_the_exported_ones(monkeypatch):
    with Path(".config/gcp/foo-dev.env").open("a") as stream:
        stream.write("CLUSTER_NAME=dev-cluster\nLOCATION=asia-northeast1-a\n")
    monkeypatch.setenv("CLUSTER_NAME", "wrong-cluster")
    monkeypatch.setenv("LOCATION", "wrong-zone")
    monkeypatch.setenv("INSTANCE_NAME", "wrong-instance")
    monkeypatch.setenv("BILLING_TABLE", "wrong-table")
    result = run(
        CLOUD,
        "bash",
        "-c",
        'echo "$CLUSTER_NAME $LOCATION ${INSTANCE_NAME-unset} ${BILLING_TABLE-unset}"',
        separate=True,
        GCP_TARGET="foo-dev",
    )
    assert result.stdout == "dev-cluster asia-northeast1-a unset unset"
    result = run(
        CLOUD,
        "bash",
        "-c",
        'echo "${CLUSTER_NAME-unset} ${LOCATION-unset}"',
        separate=True,
        GCP_TARGET="foo-prod",
    )
    assert result.stdout == "unset unset"


def test_only_the_selected_target_file_can_enable_the_delete_command():
    (Path.home() / "dotfiles").symlink_to(ROOT.parent)
    with Path(".config/gcp/foo-dev.env").open("a") as stream:
        stream.write("DELETE_ENABLED=ON\n")
    result = run(
        BIN / "gcp",
        "delete",
        "gcs-prefix",
        "gs://my-bucket/tmp/",
        code=None,
        GCP_TARGET="foo-prod",
        DELETE_ENABLED="ON",
    )
    assert "No such command 'delete'" in result.stdout
    result = run(
        BIN / "gcp",
        "delete",
        "gcs-prefix",
        "gs://my-bucket/tmp/",
        code=None,
        GCP_TARGET="foo-dev",
        DELETE_ENABLED="OFF",
    )
    assert "No active account. Sign in with gcp login." in result.stdout
    for task in [
        "project",
        "default-network",
        "artifacts",
        "pubsub",
        "secretmanager",
        "cloudrun",
    ]:
        result = run(
            BIN / "gcp",
            "delete",
            task,
            code=None,
            GCP_TARGET="foo-prod",
            DELETE_ENABLED="ON",
        )
        assert "No such command 'delete'" in result.stdout
        result = run(
            BIN / "gcp",
            "delete",
            task,
            code=None,
            GCP_TARGET="foo-dev",
            DELETE_ENABLED="OFF",
        )
        assert "No active account" in result.stdout


def test_the_target_wins_over_an_exported_project():
    result = run(
        CLOUD,
        "printenv",
        "CLOUDSDK_CORE_PROJECT",
        separate=True,
        GCP_TARGET="foo-dev",
        CLOUDSDK_CORE_PROJECT="staging",
    )
    assert result.stdout == "dev-project"


def test_without_a_target_gcloud_uses_no_saved_project():
    result = run(
        BIN / "gcloud",
        "config",
        "get-value",
        "project",
        code=None,
        separate=True,
    )
    assert "gcp use" in result.stderr
    assert not result.stdout


def test_without_a_target_kubectl_has_no_cluster_and_cannot_save_one():
    result = run(
        BIN / "kubectl",
        "config",
        "current-context",
        code=None,
        separate=True,
    )
    assert "gcp use" in result.stderr
    run(
        BIN / "kubectl",
        "config",
        "set-context",
        "leftover",
        code=None,
        separate=True,
    )


def test_a_target_without_a_file_stops_and_says_how_to_add_it():
    result = run(
        BIN / "gcloud",
        "version",
        code=2,
        separate=True,
        GCP_TARGET="missing",
    )
    assert "gcp target add missing" in result.stderr


def stub_docker(monkeypatch):
    monkeypatch.setenv("PATH", str(Path.cwd() / "bin"), prepend=os.pathsep)
    Path("bin").mkdir(parents=True, exist_ok=True)
    stub(
        Path("bin/docker"),
        '#!/bin/sh\necho "$* project=${CLOUDSDK_CORE_PROJECT-unset}"\n',
    )


def test_project_listing_ignores_the_selected_target(monkeypatch):
    stub_docker(monkeypatch)
    result = run(BIN / "gcloud", "projects", "list", GCP_TARGET="foo-dev")
    assert "--env-file /dev/null" in result.stdout
    assert "gcloud projects list project=unset" in result.stdout


def test_the_launcher_does_not_publish_a_port_for_ordinary_commands(monkeypatch):
    stub_docker(monkeypatch)
    result = run(BIN / "kubectl", "version", separate=True)
    assert f"run --rm -q -T -v {Path.cwd()}:{Path.cwd()}" in result.stdout


def test_sign_in_needs_no_target_file_and_gets_no_project(monkeypatch):
    stub_docker(monkeypatch)
    for target in ["", "missing", "foo-dev"]:
        result = run(BIN / "gcloud", "auth", "login", separate=True, GCP_TARGET=target)
        assert "--env-file /dev/null" in result.stdout
        assert "gcloud auth login project=unset" in result.stdout
        assert not result.stderr


def test_compose_shows_image_pulls_before_both_sign_in_prompts_and_stays_quiet_for_other_commands(
    monkeypatch,
):
    stub_docker(monkeypatch)
    result = run(BIN / "gcloud", "auth", "login", "--no-launch-browser")
    assert " -q " not in result.stdout
    result = run(
        BIN / "gcloud",
        "auth",
        "application-default",
        "login",
        "--no-launch-browser",
    )
    assert " -q " not in result.stdout
    result = run(BIN / "gcloud", "auth", "list")
    assert " -q " in result.stdout
    result = run(BIN / "gcloud", "version")
    assert " -q " in result.stdout


def test_compose_gets_a_terminal_only_when_stdin_stdout_and_stderr_all_are_one(
    monkeypatch,
):
    monkeypatch.setenv("PATH", str(Path.cwd() / "bin"), prepend=os.pathsep)
    Path("bin").mkdir(parents=True, exist_ok=True)
    stub(Path("bin/docker"), f'#!/bin/sh\necho "$*" >"{Path.cwd()!s}/docker-args"\n')
    gcloud = shlex.quote(str(BIN / "gcloud"))
    kubectl = shlex.quote(str(BIN / "kubectl"))
    terminal("sh", "-c", f"{gcloud} version")
    assert " -T " not in Path("docker-args").read_text()
    for command in [
        f"{kubectl} get nosuch 2>errors.log",
        f"{gcloud} auth login 2>errors.log",
        f"{gcloud} version >out.log",
        f"echo x | {kubectl} apply -f -",
    ]:
        terminal("sh", "-c", command)
        assert " -T " in Path("docker-args").read_text()
    run(BIN / "gcloud", "version")
    assert " -T " in Path("docker-args").read_text()


def test_without_a_target_sdk_settings_are_ignored_and_explicit_flags_work(monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "staging")
    monkeypatch.setenv("CLOUDSDK_ACTIVE_CONFIG_NAME", "other")
    result = run(CLOUD, "printenv", "-0", separate=True)
    env = dict(item.split("=", 1) for item in result.stdout.split("\0") if item)
    assert env["CLOUDSDK_CORE_PROJECT"] == ""
    assert "CLOUDSDK_ACTIVE_CONFIG_NAME" not in env
    result = run(
        BIN / "gcloud",
        "--project=demo-project",
        "config",
        "get-value",
        "project",
        separate=True,
    )
    assert result.stdout == "demo-project"


def test_kubectl_and_k9s_stop_when_kubeconfig_selects_another_file(monkeypatch):
    monkeypatch.setenv("KUBECONFIG", f"{Path.cwd()}/staging.yaml")
    for command in ["kubectl", "k9s"]:
        result = run(BIN / command, "version", code=None, separate=True)
        assert "--kubeconfig" in result.stderr


def test_an_empty_kubeconfig_means_the_default_as_in_kubectl():
    run(BIN / "kubectl", "version", "--client", KUBECONFIG="")


def test_invalid_target_does_not_echo_passwords_in_compose_errors():
    Path(".config/gcp/dev.env").write_text(
        'GOOGLE_CLOUD_PROJECT=demo-project\nMYSQL_PWD="not-for-display\n'
    )
    for command in [
        (BIN / "gcloud", "version"),
        (ROOT / ".venv/bin/python", "-E", ROOT / "src", "gcp", "trigger", "list"),
    ]:
        result = run(*command, GCP_TARGET="dev", code=None)
        assert "dev.env" in result.stdout
        assert "not-for-display" not in result.stdout
