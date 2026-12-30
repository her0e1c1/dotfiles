import json
import shutil
import subprocess

import pytest

from gcp_cli.config import target_file
from gcp_cli.runner import ROOT

CLUSTER = (
    "COMPOSE_PROJECT_NAME=other-project\n"
    "GOOGLE_CLOUD_PROJECT=demo-project\n"
    "CLUSTER_NAME=demo-cluster\n"
    "GKE_LOCATION=asia-northeast1-a\n"
)
TABLE = "demo-billing.export.gcp_billing_export_resource_v1_X"
SETTINGS = CLUSTER + (
    "DEFAULT_LOCATION=asia-northeast1\n"
    "INSTANCE_NAME=demo-instance\n"
    "MYSQL_PWD=demo-password\n"
    f"BILLING_TABLE={TABLE}\n"
)


def config(*command):
    output = subprocess.check_output([*command, "config", "--format", "json"], text=True)
    return json.loads(output)


def cloud_config(target=None):
    command = [
        "docker",
        "compose",
        "--env-file",
        target or "/dev/null",
        "-f",
        ROOT / "compose.yaml",
    ]
    if target:
        command.extend(["-p", "gcp", "-f", ROOT / "compose.target.yaml"])
    return config(*command)


@pytest.fixture
def sql(target_env, tmp_path, monkeypatch):
    for name in ("sql.sh", "target.sh", "compose.sql.yaml"):
        shutil.copy(ROOT / name, tmp_path)
    target_env.write_text(SETTINGS)
    for key in (
        "COMPOSE_PROJECT_NAME",
        "GOOGLE_CLOUD_PROJECT",
        "INSTANCE_NAME",
        "DEFAULT_LOCATION",
        "MYSQL_PWD",
    ):
        monkeypatch.setenv(key, "wrong")
    monkeypatch.setenv("COMPOSE_FILE", "missing.yaml")
    return tmp_path / "sql.sh"


def test_default_project_and_container_names():
    config = cloud_config()
    assert config["name"] == "gcp"
    assert config["services"]["gcloud"].get("container_name") is None


@pytest.mark.parametrize("exported", [False, True])
def test_cloud_sdk_uses_shell_project_and_configuration(monkeypatch, exported):
    settings = {
        "CLOUDSDK_CORE_PROJECT": "custom-project",
        "CLOUDSDK_ACTIVE_CONFIG_NAME": "custom-config",
    }
    if exported:
        for key, value in settings.items():
            monkeypatch.setenv(key, value)
    env = cloud_config()["services"]["gcloud"]["environment"]
    for key, value in settings.items():
        assert env.get(key) == (value if exported else None)


def test_target_supplies_cloud_settings_without_mysql_password(target_env, monkeypatch):
    target_env.write_text(SETTINGS)
    monkeypatch.setenv("MYSQL_PWD", "wrong-password")
    monkeypatch.setenv("COMPOSE_PROJECT_NAME", "wrong-project")
    config = cloud_config(target_env)
    assert config["name"] == "gcp"
    assert set(config["services"]) == {"gcloud"}
    env = config["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    assert env["CLUSTER_NAME"] == "demo-cluster"
    assert env["GKE_LOCATION"] == "asia-northeast1-a"
    assert env["INSTANCE_NAME"] == "demo-instance"
    assert env["DEFAULT_LOCATION"] == "asia-northeast1"
    assert env["BILLING_TABLE"] == TABLE
    assert env.get("MYSQL_PWD") is None


def test_new_target_needs_only_a_project(cli, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    cli("target", "add", "dev", "--project", "demo-project")
    env = cloud_config(target_file())["services"]["gcloud"]["environment"]
    assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
    for key in (
        "DEFAULT_LOCATION",
        "CLUSTER_NAME",
        "GKE_LOCATION",
        "INSTANCE_NAME",
        "BILLING_TABLE",
    ):
        assert env.get(key) is None


@pytest.mark.parametrize(
    ("settings", "error"),
    [
        (CLUSTER, "DEFAULT_LOCATION is required"),
        (
            SETTINGS.replace("GOOGLE_CLOUD_PROJECT=demo-project\n", ""),
            "GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit",
        ),
        (SETTINGS.replace("INSTANCE_NAME=demo-instance\n", ""), "INSTANCE_NAME is required"),
    ],
)
def test_sql_requires_connection_settings_in_target(sql, target_env, settings, error):
    target_env.write_text(settings)
    result = subprocess.run([sql, "config", "--quiet"], capture_output=True, text=True, check=False)
    assert result.returncode != 0 and error in result.stderr


def test_sql_services_share_one_healthy_proxy_and_target_password(sql):
    selected = config(sql)
    assert selected["name"] == "dev-gcp-dev"
    services = selected["services"]
    proxy = services["proxy-sql"]
    assert proxy["command"][-1] == "demo-project:asia-northeast1:demo-instance"
    assert proxy["healthcheck"]["test"][:3] == ["CMD", "/cloud-sql-proxy", "wait"]
    for name in ("mysql", "mysql8", "schemaspy", "adminer"):
        service = services[name]
        assert service["environment"]["MYSQL_HOST"] == "proxy-sql"
        assert service["environment"]["MYSQL_PWD"] == "demo-password"
        dependency = service["depends_on"]["proxy-sql"]
        assert dependency["required"] and dependency["condition"] == "service_healthy"


def test_only_default_mysql_client_requests_server_public_key(sql):
    services = config(sql)["services"]
    client = "/workspace/scripts/mysql/client.sh"
    assert services["mysql"]["image"] == "mysql:9.7"
    assert services["mysql"]["command"] == [client, "--get-server-public-key"]
    assert services["mysql8"]["image"] == "mysql:8.0"
    assert services["mysql8"]["command"] == [client]


@pytest.mark.parametrize(
    ("other", "settings", "instance", "password"),
    [
        (
            "prod",
            SETTINGS.replace("demo-", "prod-"),
            "prod-project:asia-northeast1:prod-instance",
            "prod-password",
        ),
        (
            "dev-batch",
            SETTINGS.replace("demo-instance", "batch-instance"),
            "demo-project:asia-northeast1:batch-instance",
            "demo-password",
        ),
    ],
)
def test_sql_networks_instances_and_reports_are_per_target_even_for_same_project(
    sql, target_env, monkeypatch, other, settings, instance, password
):
    sql.with_name(".env").write_text("GOOGLE_CLOUD_PROJECT=local-project\n")
    target_env.with_name(f"{other}.env").write_text(settings)
    dev = config(sql)
    monkeypatch.setenv("GCP_TARGET", other)
    selected = config(sql)
    assert dev["name"] == "dev-gcp-dev"
    assert (
        dev["services"]["proxy-sql"]["command"][-1] == "demo-project:asia-northeast1:demo-instance"
    )
    assert selected["name"] == f"dev-gcp-{other}"
    assert selected["networks"]["default"]["name"] != dev["networks"]["default"]["name"]
    services = selected["services"]
    assert services["proxy-sql"]["command"][-1] == instance
    assert services["mysql"]["environment"]["MYSQL_PWD"] == password
    for config_data, name in ((dev, "dev"), (selected, other)):
        group = config_data["services"]
        assert group["mysql"]["environment"]["OUTPUT_FILE"] == f"upgrade-check.{name}.txt"
        assert group["schemaspy"]["volumes"][0]["source"].endswith(f"/.docker/schemaspy/{name}")


def test_sql_reuses_external_cloud_credentials(sql):
    volume = config(sql)["volumes"]["gcloud_config"]
    assert volume["external"]
    assert volume["name"] == cloud_config()["volumes"]["gcloud_config"]["name"]


@pytest.mark.parametrize(
    ("name", "message"),
    [
        (None, "Choose the target to use with gcp use or GCP_TARGET"),
        ("../escape", "A target needs a name"),
        ("missing", "gcp target add missing"),
    ],
)
def test_sql_rejects_invalid_targets_even_with_local_dotenv(
    sql, target_env, monkeypatch, name, message
):
    sql.with_name(".env").write_text(SETTINGS)
    (target_env.parent.parent / "escape.env").write_text(SETTINGS)
    if name is None:
        monkeypatch.delenv("GCP_TARGET")
    else:
        monkeypatch.setenv("GCP_TARGET", name)
    result = subprocess.run([sql, "config", "--quiet"], capture_output=True, text=True, check=False)
    assert result.returncode == 2
    assert message in result.stderr
    assert "gcp target add" in result.stderr
