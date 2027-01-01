import json
from contextlib import contextmanager
from pathlib import Path
from uuid import uuid4

import pytest

from tests.support import ROOT, run


@pytest.fixture
def project(root, monkeypatch):
    run("gcp", "target", "add", "smoke", "--project", "smoke-project")
    monkeypatch.setenv("GCP_TARGET", "smoke")
    work = root / "gcloud smoke"
    work.mkdir()
    monkeypatch.chdir(work)
    return Path.home() / ".config/gcp/smoke.env"


@pytest.mark.parametrize(
    "command",
    [
        ("gcloud", "version"),
        ("bq", "version"),
        ("kubectl", "version", "--client"),
        ("k9s", "version"),
        ("gcloud.sh", "gke-gcloud-auth-plugin", "--version"),
    ],
)
def test_installed_tool_reports_its_version(project, command):
    run(*command)


def test_gcloud_reads_flags_from_files_and_stdin(project):
    flags = Path("my flags.yaml")
    flags.write_text("--project: file-project\n")
    command = ("gcloud", "config", "get-value", "core/project")
    for path in (flags, flags.resolve()):
        assert (
            run(*command, f"--flags-file={path}", separate=True).stdout
            == "file-project"
        )
    result = run(
        *command,
        "--flags-file=/dev/stdin",
        stdin="--project: pipe-project\n",
        separate=True,
    )
    assert result.stdout == "pipe-project"


def test_kubectl_reads_a_local_manifest(project):
    manifest = Path("my config.yaml")
    manifest.write_text(
        "apiVersion: v1\nkind: ConfigMap\nmetadata: {name: smoke-config}\n"
    )
    result = run(
        "kubectl",
        "label",
        "--local",
        "-f",
        manifest,
        "smoke=yes",
        "-o",
        "jsonpath={.metadata.labels.smoke}",
        separate=True,
    )
    assert result.stdout == "yes"


@contextmanager
def empty_volume():
    name = run("docker", "volume", "create", separate=True).stdout
    try:
        yield name
    finally:
        run("docker", "volume", "rm", name)


@pytest.fixture
def saved_settings(root):
    path = root / "compose.yaml"
    config = json.loads(path.read_text())
    config["volumes"] = {}
    with empty_volume() as sdk, empty_volume() as kube:
        names = {"/config/gcloud": sdk, "/root/.kube": kube}
        for mount in config["services"]["gcloud"]["volumes"]:
            if mount["target"] in names:
                name = names[mount["target"]]
                config["volumes"][name] = {"external": True}
                mount.update(type="volume", source=name)
        path.write_text(json.dumps(config))
        yield


def test_settings_persist_without_overriding_the_selected_project(
    project, saved_settings
):
    run("gcloud", "config", "set", "core/project", "leftover-project")
    command = ("gcloud", "config", "get-value", "core/project")
    unset = run(*command, GCP_TARGET="", code=1, separate=True)
    assert not unset.stdout
    assert "project property is set to the empty string" in unset.stderr
    Path(".env").write_text(
        "COMPOSE_PROJECT_NAME=wrong-project\nCOMPOSE_FILE=missing.yaml\n"
    )
    assert run(*command, separate=True).stdout == "smoke-project"
    assert (
        run(
            *command,
            CLOUDSDK_CORE_PROJECT="staging",
            CLOUDSDK_ACTIVE_CONFIG_NAME="other",
            separate=True,
        ).stdout
        == "smoke-project"
    )
    other = f"other-{uuid4().hex}"
    run("gcloud", "version", COMPOSE_PROJECT_NAME=other)
    assert not run(
        "docker",
        "volume",
        "ls",
        "-q",
        "--filter",
        f"label=com.docker.compose.project={other}",
    ).stdout
    run("kubectl", "config", "set-context", "smoke-context")
    run("kubectl", "config", "use-context", "smoke-context")


def test_script_settings_follow_the_selected_target(project):
    with project.open("a") as stream:
        stream.write("LOCATION=asia-northeast1-a\nINSTANCE_NAME=smoke\n")
    project.with_name("other.env").write_text("GOOGLE_CLOUD_PROJECT=smoke-other\n")
    command = (
        "gcloud.sh",
        "bash",
        "-c",
        'echo "$CLOUDSDK_CORE_PROJECT ${LOCATION-unset} ${INSTANCE_NAME-unset}"',
    )
    result = run(
        *command,
        GOOGLE_CLOUD_PROJECT="wrong",
        LOCATION="wrong",
        INSTANCE_NAME="wrong",
        separate=True,
    )
    assert result.stdout == "smoke-project asia-northeast1-a smoke"
    assert (
        run(*command, GCP_TARGET="other", separate=True).stdout
        == "smoke-other unset unset"
    )


def test_mysql_clients_start_without_the_proxy(monkeypatch):
    for key in ("MYSQL_PWD", "MYSQL_USER", "MYSQL_DATABASE"):
        monkeypatch.delenv(key, raising=False)
    monkeypatch.setenv("GCP_SQL_REGION", "asia-northeast1")
    monkeypatch.setenv("GOOGLE_CLOUD_PROJECT", "smoke-project")
    monkeypatch.setenv("INSTANCE_NAME", "smoke")
    compose = (
        "docker",
        "compose",
        "-p",
        f"smoke-{uuid4().hex}",
        "--env-file",
        "/dev/null",
        "-f",
        ROOT / "compose.sql.yaml",
    )
    with empty_volume() as sdk:
        override = Path("smoke.json")
        override.write_text(json.dumps({"volumes": {"gcloud_config": {"name": sdk}}}))
        compose = (*compose, "-f", override)
        client = (*compose, "run", "--rm", "-T", "--no-deps")
        try:
            run(*client, "mysql", "sh", "-ec", "mysql --version && mysqlsh --version")
            run(*client, "mysql8", "mysql", "--version")
        finally:
            run(*compose, "down")
