import json
import os
import shutil
from pathlib import Path

from gcp_cli.commands.sql import mysql_config
from tests.support import ROOT, run, stub

from .base import SmokeCase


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


class ComposeConfig(SmokeCase):
    def setUp(self):
        super().setUp()
        os.environ.pop("DOCKER_CONTEXT", None)
        os.environ["DOCKER_HOST"] = "unix:///nonexistent/docker.sock"
        for source in ROOT.glob("compose*.yaml"):
            shutil.copy2(source, self.root)
        os.environ["GCP_TARGET"] = "foo-dev"
        (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
        Path("bin").mkdir(parents=True, exist_ok=True)
        os.environ["COMPOSE_PROJECT_NAME"] = "wrong-project"
        os.environ["COMPOSE_FILE"] = "missing.yaml"
        os.environ["GOOGLE_CLOUD_PROJECT"] = "wrong-project"
        os.environ["CLUSTER_NAME"] = "wrong-cluster"
        os.environ["LOCATION"] = "wrong-zone"
        os.environ["INSTANCE_NAME"] = "wrong-instance"
        os.environ["MYSQL_PWD"] = "wrong-password"
        os.environ["MYSQL_USER"] = "wrong-user"
        os.environ["MYSQL_DATABASE"] = "wrong-db"
        os.environ["BILLING_TABLE"] = "wrong-table"
        os.environ["CLOUDSDK_CORE_PROJECT"] = "wrong-project"
        os.environ["CLOUDSDK_ACTIVE_CONFIG_NAME"] = "wrong-config"

    def test_the_cli_defaults_to_the_gcp_project_and_leaves_container_names_to_compose(
        self,
    ):
        os.environ.pop("COMPOSE_PROJECT_NAME", None)
        config = compose()
        assert config["name"] == "gcp"
        assert config["services"]["gcloud"].get("container_name") is None

    def test_the_launcher_ignores_exported_sdk_settings(self):
        configure_cluster()
        env = target_config()["services"]["gcloud"]["environment"]
        assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
        assert "CLOUDSDK_ACTIVE_CONFIG_NAME" not in env

    def test_the_host_commands_stop_instead_of_ignoring_kubeconfig(self):
        stub(Path("bin/docker"), "#!/bin/sh\necho docker >&2\nexit 99\n")
        result = run(
            self.bin / "kubectl",
            "get",
            "pods",
            code=2,
            separate=True,
            KUBECONFIG=f"{Path.cwd()}/staging.yaml",
        )
        assert f"KUBECONFIG={Path.cwd()}/staging.yaml is set" in result.stderr

    def test_a_new_target_file_has_the_project_and_needs_nothing_else(self):
        os.environ.pop("CLOUDSDK_CORE_PROJECT", None)
        run("gcp", "target", "add", "foo-dev", "--project", "demo-project")
        env = target_config()["services"]["gcloud"]["environment"]
        assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
        assert all(
            env.get(key) is None
            for key in ["LOCATION", "CLUSTER_NAME", "INSTANCE_NAME", "BILLING_TABLE"]
        )

    def test_a_target_adds_its_project_and_script_settings_to_the_launcher_without_the_mysql_password(
        self,
    ):
        configure_sql()
        os.environ.pop("CLOUDSDK_CORE_PROJECT", None)
        config = target_config()
        assert config["name"] == "gcp"
        assert list(config["services"]) == ["gcloud"]
        env = config["services"]["gcloud"]["environment"]
        assert env["CLOUDSDK_CORE_PROJECT"] == "demo-project"
        assert env["CLUSTER_NAME"] == "demo-cluster"
        assert env["LOCATION"] == "asia-northeast1-a"
        assert env["INSTANCE_NAME"] == "demo-instance"
        assert (
            env["BILLING_TABLE"]
            == "demo-billing.export.gcp_billing_export_resource_v1_X"
        )
        assert env.get("MYSQL_PWD") is None

    def test_sql_clients_require_the_target_location_even_when_the_shell_exports_one(
        self,
    ):
        (Path.home() / ".config/gcp/foo-dev.env").write_text(
            "GOOGLE_CLOUD_PROJECT=demo-project\nINSTANCE_NAME=demo-instance\n"
        )
        result = sql_config(code=None, separate=True)
        assert "LOCATION is required" in result.stderr

    def test_sql_clients_use_the_region_of_the_target_zone_in_the_proxy_connection_name(
        self,
    ):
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

    def test_both_mysql_clients_wait_for_the_cloud_sql_proxy_to_be_healthy(self):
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

    def test_only_the_default_mysql_client_requests_the_server_public_key(self):
        configure_sql()
        services = json.loads(sql_config().stdout)["services"]
        assert services["mysql"]["image"] == "mysql:9.7"
        assert services["mysql"]["command"] == ["mysql", "--get-server-public-key"]
        assert not services["mysql"].get("volumes")
        assert services["mysql8"]["image"] == "mysql:8.0"
        assert services["mysql8"]["command"] == ["mysql"]
        assert not services["mysql8"].get("volumes")

    def test_an_inline_target_overrides_the_worktree_default_and_keeps_the_proxy_and_network_separate(
        self,
    ):
        configure_sql()
        targets = Path.home() / ".config/gcp"
        (targets / "foo-prod.env").write_text(
            (targets / "foo-dev.env").read_text().replace("demo-", "prod-")
        )
        dev = json.loads(sql_config().stdout)
        prod = json.loads(sql_config(GCP_TARGET="foo-prod").stdout)
        assert dev["networks"]["default"]["name"] != prod["networks"]["default"]["name"]
        s = prod["services"]
        assert (
            s["proxy-sql"]["command"][-1]
            == "prod-project:asia-northeast1:prod-instance"
        )
        assert s["mysql"]["environment"]["MYSQL_PWD"] == "prod-password"
        assert s["schemaspy"]["volumes"][0]["source"].endswith(
            "/.docker/schemaspy/foo-prod"
        )
        assert prod["name"] == "dev-gcp-foo-prod"

    def test_two_regions_in_the_same_project_use_separate_sql_services(self):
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
        assert (
            dev["networks"]["default"]["name"] != batch["networks"]["default"]["name"]
        )
        a, b = (dev["services"], batch["services"])
        assert (
            a["proxy-sql"]["command"][-1]
            == "demo-project:asia-northeast1:demo-instance"
        )
        assert (
            b["proxy-sql"]["command"][-1] == "demo-project:us-central1:batch-instance"
        )
        assert (
            a["schemaspy"]["volumes"][0]["source"]
            != b["schemaspy"]["volumes"][0]["source"]
        )

    def test_sql_services_stop_without_a_project_in_the_target_file_and_say_how_to_set_it(
        self,
    ):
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

    def test_sql_services_reuse_the_sign_in_volume_and_leave_it_alone_when_they_stop(
        self,
    ):
        configure_sql()
        volume = json.loads(sql_config().stdout)["volumes"]["gcloud_config"]
        assert volume["external"]
        assert volume["name"] == compose()["volumes"]["gcloud_config"]["name"]

    def test_sql_services_reject_missing_or_invalid_targets_even_with_a_local_env(self):
        configure_sql()
        shutil.copy2(f"{Path.home() / '.config/gcp'}/foo-dev.env", ".env")
        shutil.copy2(
            f"{Path.home() / '.config/gcp'}/foo-dev.env",
            f"{Path.home()}/.config/escape.env",
        )
        os.environ.pop("GCP_TARGET", None)
        result = sql_config(code=2, separate=True)
        assert "Choose the target to use with gcp use or GCP_TARGET" in result.stderr
        assert "gcp target add" in result.stderr
        sql_config(code=2, separate=True, GCP_TARGET="../escape")
        result = sql_config(code=2, separate=True, GCP_TARGET="missing")
        assert "gcp target add missing" in result.stderr

    def test_auth_reset_refuses_to_delete_either_volume_while_another_target_is_using_it(
        self,
    ):
        stub(
            Path("bin/docker"),
            r"""#!/bin/sh
[ "$1" = ps ] && echo running-proxy || touch attempted-reset
""",
        )
        result = run("gcp", "auth", "reset", code=1, separate=True)
        assert "Credentials are in use" in result.stderr
        assert not Path("attempted-reset").exists()

    def test_target_list_cloud_and_sql_share_compose_interpolation_and_literal_passwords(
        self,
    ):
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
            services["proxy-sql"]["command"][-1]
            == "demo-project:asia-northeast1:demo-db"
        )
        _, _, mysql = mysql_config("mysql")
        assert mysql["environment"]["MYSQL_PWD"] == "p # ${PREFIX} $word"
        assert services["mysql"]["environment"]["MYSQL_DATABASE"] == "asia-northeast1-a"

    def test_cloud_tools_run_compose_without_python(self):
        Path(".venv").unlink()
        for tool in ("gcloud", "bq", "kubectl", "k9s"):
            with self.subTest(tool=tool):
                configure_cluster()
                stub(
                    self.bin / "docker",
                    '#!/bin/sh\n[ "$8" = config ] && exit 0\nprintf "%s\\n" "$@"\ncat\nexit 7\n',
                )
                result = run(
                    self.bin / tool,
                    "-p",
                    "release * $v",
                    "",
                    stdin="input",
                    separate=True,
                    code=7,
                    PATH=f"{self.bin}:/usr/bin:/bin",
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
