import json
import shutil
from pathlib import Path

import pytest

from gcp_cli.commands.sql import mysql_config
from tests.support import ROOT, run, stub


def sql_config(**options):
    return run(
        ".venv/bin/python",
        "-c",
        'from gcp_cli.commands.sql import exec_compose; exec_compose("config", "--format", "json")',
        PYTHONPATH="src",
        **options,
    )


def compose():
    return json.loads(
        run(
            "docker",
            "compose",
            "--env-file",
            "/dev/null",
            "-f",
            "compose.yaml",
            "config",
            "--format",
            "json",
        ).stdout
    )


def configure_cluster():
    (
        Path.home() / ".config/gcp/foo-dev.env"
    ).write_text(r"""COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
LOCATION=asia-northeast1-a
""")


def configure_sql():
    configure_cluster()
    with (Path.home() / ".config/gcp/foo-dev.env").open("a") as stream:
        stream.write(r"""INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
MYSQL_USER=demo-user
MYSQL_DATABASE=demo-db
BILLING_TABLE=demo-billing.export.gcp_billing_export_resource_v1_X
AUTHORIZED_CIDR=192.0.2.1/32
CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT=deployer@demo-project.iam.gserviceaccount.com
""")


def target_config():
    stub(
        Path("bin/docker"),
        r"""#!/usr/bin/env bash
for arg in "$@"; do
  [[ $arg != config ]] || exec "$REAL_DOCKER" "$@"
  [[ $arg != run ]] || break
  args+=("$arg")
done
exec "$REAL_DOCKER" "${args[@]}" config --format json
""",
    )
    return json.loads(run("gcloud", "version", separate=True).stdout)


@pytest.fixture(autouse=True)
def compose_settings(root, monkeypatch):
    monkeypatch.delenv("DOCKER_CONTEXT", raising=False)
    monkeypatch.setenv("DOCKER_HOST", "unix:///nonexistent/docker.sock")
    for source in ROOT.glob("compose*.yaml"):
        shutil.copy2(source, root)
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    monkeypatch.setenv("COMPOSE_PROJECT_NAME", "wrong-project")
    monkeypatch.setenv("COMPOSE_FILE", "missing.yaml")
    monkeypatch.setenv("GOOGLE_CLOUD_PROJECT", "wrong-project")
    monkeypatch.setenv("CLUSTER_NAME", "wrong-cluster")
    monkeypatch.setenv("LOCATION", "wrong-zone")
    monkeypatch.setenv("INSTANCE_NAME", "wrong-instance")
    monkeypatch.setenv("MYSQL_PWD", "wrong-password")
    monkeypatch.setenv("MYSQL_USER", "wrong-user")
    monkeypatch.setenv("MYSQL_DATABASE", "wrong-db")
    monkeypatch.setenv("BILLING_TABLE", "wrong-table")
    monkeypatch.setenv("AUTHORIZED_CIDR", "203.0.113.1/32")
    monkeypatch.setenv("CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT", "wrong@example.com")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "wrong-project")
    monkeypatch.setenv("CLOUDSDK_ACTIVE_CONFIG_NAME", "wrong-config")


def test_the_cli_defaults_to_the_gcp_project_and_leaves_container_names_to_compose(
    monkeypatch,
):
    monkeypatch.delenv("COMPOSE_PROJECT_NAME", raising=False)
    config = compose()
    assert config["name"] == "gcp"
    assert config["services"]["gcloud"].get("container_name") is None


def test_the_launcher_ignores_exported_sdk_settings():
    configure_cluster()
    env = target_config()["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert "CLOUDSDK_ACTIVE_CONFIG_NAME" not in env


def test_the_host_commands_stop_instead_of_ignoring_kubeconfig(root):
    stub(Path("bin/docker"), "#!/bin/sh\necho docker >&2\nexit 99\n")
    result = run(
        root / "bin" / "kubectl",
        "get",
        "pods",
        code=2,
        separate=True,
        KUBECONFIG=f"{Path.cwd()}/staging.yaml",
    )
    assert f"KUBECONFIG={Path.cwd()}/staging.yaml is set" in result.stderr


def test_a_new_target_file_has_the_project_and_needs_nothing_else(monkeypatch):
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    run("gcp", "target", "add", "foo-dev", "--project", "demo-project")
    env = target_config()["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert all(
        env.get(key) is None
        for key in [
            "LOCATION",
            "CLUSTER_NAME",
            "INSTANCE_NAME",
            "BILLING_TABLE",
            "AUTHORIZED_CIDR",
            "CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT",
        ]
    )


def test_a_target_adds_its_project_and_script_settings_to_the_launcher_without_the_mysql_password(
    monkeypatch,
):
    configure_sql()
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    config = target_config()
    assert config["name"] == "gcp"
    assert list(config["services"]) == ["gcloud"]
    env = config["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert env["CLUSTER_NAME"] == "demo-cluster"
    assert env["LOCATION"] == "asia-northeast1-a"
    assert env["INSTANCE_NAME"] == "demo-instance"
    assert env["AUTHORIZED_CIDR"] == "192.0.2.1/32"
    assert (
        env["CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT"]
        == "deployer@demo-project.iam.gserviceaccount.com"
    )
    assert (
        env["BILLING_TABLE"] == "demo-billing.export.gcp_billing_export_resource_v1_X"
    )
    assert env.get("MYSQL_PWD") is None


def test_sql_clients_require_the_target_location_even_when_the_shell_exports_one():
    (Path.home() / ".config/gcp/foo-dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=demo-project\nINSTANCE_NAME=demo-instance\n"
    )
    result = sql_config(code=None, separate=True)
    assert "LOCATION is required" in result.stderr


def test_sql_clients_use_the_region_of_the_target_zone_in_the_proxy_connection_name():
    configure_sql()
    config = json.loads(sql_config().stdout)
    assert config["name"] == "dev-gcp-foo-dev"
    services = config["services"]
    assert (
        services["proxy-sql"]["command"][-1]
        == "demo-project:asia-northeast1:demo-instance"
    )
    for client in ("mysql", "mysql8", "schemaspy", "adminer"):
        env = services[client]["environment"]
        assert env["MYSQL_HOST"] == "proxy-sql"
        assert env["MYSQL_PWD"] == "demo-password"
        assert env["MYSQL_USER"] == "demo-user"
        assert env["MYSQL_DATABASE"] == "demo-db"


def test_both_mysql_clients_wait_for_the_cloud_sql_proxy_to_be_healthy():
    configure_sql()
    services = json.loads(sql_config().stdout)["services"]
    assert services["proxy-sql"]["healthcheck"]["test"][:3] == [
        "CMD",
        "/cloud-sql-proxy",
        "wait",
    ]
    for name in ["mysql", "mysql8"]:
        dep = services[name]["depends_on"]["proxy-sql"]
        assert dep["required"]
        assert dep["condition"] == "service_healthy"


def test_clients_except_mysql_8_request_the_server_public_key():
    configure_sql()
    services = json.loads(sql_config().stdout)["services"]
    assert services["mysql"]["image"] == "mysql:9.7"
    assert services["mysql"]["command"] == ["mysql", "--get-server-public-key"]
    assert not services["mysql"].get("volumes")
    assert services["mysql8"]["image"] == "mysql:8.0"
    assert services["mysql8"]["command"] == ["mysql"]
    assert not services["mysql8"].get("volumes")
    assert "allowPublicKeyRetrieval\\=true" in services["schemaspy"]["entrypoint"][-1]


def test_an_inline_target_overrides_the_worktree_default_and_keeps_the_proxy_and_network_separate():
    configure_sql()
    targets = Path.home() / ".config/gcp"
    (targets / "foo-prod.env").write_text(
        (targets / "foo-dev.env").read_text().replace("demo-", "prod-")
    )
    dev = json.loads(sql_config().stdout)
    prod = json.loads(sql_config(GCP_TARGET="foo-prod").stdout)
    assert dev["networks"]["default"]["name"] != prod["networks"]["default"]["name"]
    s = prod["services"]
    assert s["proxy-sql"]["command"][-1] == "prod-project:asia-northeast1:prod-instance"
    assert s["mysql"]["environment"]["MYSQL_PWD"] == "prod-password"
    assert s["schemaspy"]["volumes"][0]["source"].endswith(
        "/.docker/schemaspy/foo-prod"
    )
    assert prod["name"] == "dev-gcp-foo-prod"


def test_two_regions_in_the_same_project_use_separate_sql_services():
    configure_sql()
    targets = Path.home() / ".config/gcp"
    source = (targets / "foo-dev.env").rename(targets / "dev.env")
    (targets / "dev-batch.env").write_text(
        source.read_text()
        .replace("asia-northeast1-a", "us-central1")
        .replace("demo-instance", "batch-instance")
    )
    dev = json.loads(sql_config(GCP_TARGET="dev").stdout)
    batch = json.loads(sql_config(GCP_TARGET="dev-batch").stdout)
    assert dev["name"] == "dev-gcp-dev"
    assert batch["name"] == "dev-gcp-dev-batch"
    assert dev["networks"]["default"]["name"] != batch["networks"]["default"]["name"]
    a, b = (dev["services"], batch["services"])
    assert a["proxy-sql"]["command"][-1] == "demo-project:asia-northeast1:demo-instance"
    assert b["proxy-sql"]["command"][-1] == "demo-project:us-central1:batch-instance"
    assert (
        a["schemaspy"]["volumes"][0]["source"] != b["schemaspy"]["volumes"][0]["source"]
    )


def test_sql_services_stop_without_a_project_in_the_target_file_and_say_how_to_set_it():
    configure_sql()
    target = Path.home() / ".config/gcp/foo-dev.env"
    target.write_text(
        "".join(
            line
            for line in target.read_text().splitlines(True)
            if not line.startswith("GOOGLE_CLOUD_PROJECT=")
        )
    )
    assert (
        "GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit"
        in sql_config(code=None, separate=True).stderr
    )


def test_sql_services_reuse_the_sign_in_volume_and_leave_it_alone_when_they_stop():
    configure_sql()
    volume = json.loads(sql_config().stdout)["volumes"]["gcloud_config"]
    assert volume["external"]
    assert volume["name"] == compose()["volumes"]["gcloud_config"]["name"]


def test_sql_services_reject_missing_or_invalid_targets_even_with_a_local_env(
    monkeypatch,
):
    configure_sql()
    shutil.copy2(f"{Path.home() / '.config/gcp'}/foo-dev.env", ".env")
    shutil.copy2(
        f"{Path.home() / '.config/gcp'}/foo-dev.env",
        f"{Path.home()}/.config/escape.env",
    )
    monkeypatch.delenv("GCP_TARGET", raising=False)
    result = sql_config(code=2, separate=True)
    assert "Choose the target to use with gcp use or GCP_TARGET" in result.stderr
    assert "gcp target add" in result.stderr
    sql_config(code=2, separate=True, GCP_TARGET="../escape")
    result = sql_config(code=2, separate=True, GCP_TARGET="missing")
    assert "gcp target add missing" in result.stderr


def test_auth_reset_refuses_to_delete_either_volume_while_another_target_is_using_it():
    stub(
        Path("bin/docker"),
        r"""#!/bin/sh
[ "$1" = ps ] && echo running-proxy || touch attempted-reset
""",
    )
    result = run("gcp", "auth", "reset", code=1, separate=True)
    assert "Credentials are in use" in result.stderr
    assert not Path("attempted-reset").exists()


def test_target_list_cloud_and_sql_share_compose_interpolation_and_literal_passwords():
    target = Path.home() / ".config/gcp/foo-dev.env"
    target.write_text(
        r"""GOOGLE_CLOUD_PROJECT=old-project
PREFIX=demo
export GOOGLE_CLOUD_PROJECT="${PREFIX}-project" # selected
REGION=asia-northeast1
LOCATION=${REGION}-a
CLUSTER_NAME=${PREFIX}-cluster
INSTANCE_NAME=${PREFIX}-db
MYSQL_USER=demo
MYSQL_PWD='p # ${PREFIX} $word'
MYSQL_DATABASE=${LOCATION}
""",
        newline="\r\n",
    )
    listing = run("gcp", "target", "list", separate=True)
    assert listing.stdout.splitlines()[-1].split() == [
        "*",
        "foo-dev",
        "demo-project",
        "asia-northeast1-a",
        "demo-cluster",
    ]
    assert "p #" not in listing.stdout + listing.stderr
    env = target_config()["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert env["LOCATION"] == "asia-northeast1-a"
    assert env["CLUSTER_NAME"] == "demo-cluster"
    assert "MYSQL_PWD" not in env
    Path("bin/docker").unlink()
    services = json.loads(sql_config().stdout)["services"]
    assert (
        services["proxy-sql"]["command"][-1] == "demo-project:asia-northeast1:demo-db"
    )
    _, _, mysql = mysql_config("mysql")
    assert mysql["environment"]["MYSQL_PWD"] == "p # ${PREFIX} $word"
    assert services["mysql"]["environment"]["MYSQL_DATABASE"] == "asia-northeast1-a"


@pytest.mark.parametrize("tool", ("gcloud", "bq", "kubectl", "k9s"))
def test_cloud_tools_run_compose_without_python(root, tool):
    Path(".venv").unlink()
    configure_cluster()
    stub(
        root / "bin" / "docker",
        '#!/bin/sh\n[ "$8" = config ] && exit 0\nprintf "%s\\n" "$@"\ncat\nexit 7\n',
    )
    result = run(
        root / "bin" / tool,
        "-p",
        "release * $v",
        "",
        stdin="input",
        separate=True,
        code=7,
        PATH=f"{root / 'bin'}:/usr/bin:/bin",
    )
    args = result.stdout.splitlines()
    assert args[:3] == ["compose", "-p", "gcp"]
    assert args[args.index("run") :] == [
        "run",
        "--rm",
        "-q",
        "-T",
        "-v",
        f"{Path.cwd()}:{Path.cwd()}",
        "-w",
        str(Path.cwd()),
        "gcloud",
        tool,
        "-p",
        "release * $v",
        "",
        "input",
    ]
